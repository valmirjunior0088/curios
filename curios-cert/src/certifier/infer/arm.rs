//! Entering an arm of an elimination: what is in force in it, the goal its body is read at, and whether it is an arm at all.
//!
//! **One statement, with two readers.** The rule that checks an arm ([`check`](super::check), through `check_cases`) and a reader of the finished term ([`Reader::arm`](crate::Reader::arm)) enter it here and nowhere else, so the second cannot stand under less than the first did: a term's type depends on where it stands, and a reader that put the pieces together itself would read an arm's body under what it remembered to put there.
//!
//! **Nothing of termination is here.** What an arm establishes of a size grades a call, which only the check records; it adds that around the body it checks (`Certifier::arm_graded`), and a reader of a finished term has no way to.

use {
    super::eliminate::{
        assume_case_value, assume_fields, bind_solutions, case_value, never_taken,
        unless_never_taken,
    },
    crate::{Certifier, Counted, Error},
    curios_analysis::{Invert, catch_all_tests, solve_indices},
    curios_core::{
        Atom, Build, Carrier, Entry, Free, InductType, Intrinsic, Keys, Nat, Term, goal_at,
    },
    curios_num::Binary,
};

/// Which arm of an elimination is entered.
#[derive(Clone, Copy)]
pub enum Arm<'t> {
    /// The arm at a literal: one of a `Bool`'s two, or a dispatch's key.
    Literal(&'t Term),
    /// What a dispatch takes past every one of its keys.
    PastKeys(&'t Keys),
    /// The arm at a carrier's empty value.
    Empty(&'t Carrier),
    /// The arm at one generator before the rest, each a binder of the arm's: a natural's predecessor, or a sequence's first element and what follows it.
    Generated(&'t Carrier),
    /// The arm at a constructor of the scrutinee's family, its payload the arm's binders.
    Constructor {
        family: &'t InductType,
        tag: &'t Atom,
    },
    /// What a family's elimination takes at every constructor it names no arm for, which says nothing of the scrutinee.
    Otherwise,
}

impl Arm<'_> {
    /// The value the scrutinee is in this arm, over its `binders`, and `None` for a catch-all, which stands at no one value.
    pub fn value(&self, binders: &[Free]) -> Option<Term> {
        let payload = binders.iter().map(Term::free_var).collect::<Vec<_>>();

        Some(match self {
            Arm::Literal(literal) => (*literal).clone(),
            Arm::Empty(carrier) => empty(carrier),
            Arm::Generated(carrier) => generated(carrier, &payload),
            Arm::Constructor { family, tag } => case_value(family, tag, &payload),
            Arm::PastKeys(_) | Arm::Otherwise => return None,
        })
    }
}

/// A carrier's empty value.
fn empty(carrier: &Carrier) -> Term {
    Term::intrinsic(match carrier {
        Carrier::Nat { .. } => Intrinsic::Nat(Nat::new(0usize)),
        Carrier::List { elem, .. } => Intrinsic::List {
            element: elem.clone(),
            items: Vec::new().into(),
        },
        Carrier::Bytes { .. } => Intrinsic::Bytes(Binary::empty()),
    })
}

/// One generator of `carrier` before the rest, over the binders of its arm.
fn generated(carrier: &Carrier, payload: &[Term]) -> Term {
    match (carrier, payload) {
        (Carrier::Nat { .. }, [rest]) => Term::intrinsic(Intrinsic::nat_add(
            rest.clone(),
            Term::intrinsic(Intrinsic::Nat(Nat::new(1usize))),
        )),
        (Carrier::List { elem, .. }, [first, rest]) => Term::intrinsic(Intrinsic::ListConcat {
            element: elem.clone(),
            operands: vec![
                Term::intrinsic(Intrinsic::List {
                    element: elem.clone(),
                    items: vec![first.clone()].into(),
                }),
                rest.clone(),
            ],
        }),
        (Carrier::Bytes { .. }, [first, rest]) => Term::intrinsic(Intrinsic::BytesConcat {
            operands: vec![
                Term::intrinsic(Intrinsic::BytesAppend {
                    bytes: Term::intrinsic(Intrinsic::Bytes(Binary::empty())),
                    element: first.clone(),
                }),
                rest.clone(),
            ],
        }),
        (_, payload) => unreachable!("a carrier's arm opened over {} binders", payload.len()),
    }
}

/// The types of the binders [`Arm::Generated`] opens.
fn generated_types(carrier: &Carrier) -> Vec<Term> {
    match carrier {
        Carrier::Nat { .. } => vec![Term::intrinsic(Intrinsic::NatType)],
        Carrier::List { elem, .. } => vec![
            elem.clone(),
            Term::intrinsic(Intrinsic::ListType(elem.clone())),
        ],
        Carrier::Bytes { .. } => vec![
            Term::intrinsic(Intrinsic::ByteType),
            Term::intrinsic(Intrinsic::BytesType),
        ],
    }
}

/// What a case's index equations settled before its value is put in force: the targets its constructor aims at, the variables they solved and the field reads they equated.
#[derive(Default)]
struct Indexed {
    targets: Vec<Term>,
    variables: Vec<(Free, Term)>,
    fields: Vec<(Term, Term)>,
}

/// Run `read` in the arm `arm` of an elimination of `scrutinee` at `goal`, both by value, with the arm's `binders` assumed and everything the arm knows in force, handing it the goal its body is read at. `None` where no value takes the arm, and `read` is not run or its refusal is withdrawn ([`unless_never_taken`]).
///
/// - **At a case**, the scrutinee is the case's value ([`assume_case_value`]) and the indices its constructor aims at are the scrutinee's own.
/// - **Past a dispatch's keys**, each key's test failed ([`catch_all_tests`]).
/// - **At every constructor with no arm**, nothing is known that was not.
pub fn enter<'s, T>(
    certifier: &mut Certifier<'s>,
    scrutinee: &Term,
    goal: &Term,
    arm: Arm<'_>,
    binders: &[Free],
    read: impl FnOnce(&mut Certifier<'s>, &Term) -> Result<T, Error>,
) -> Result<Option<T>, Error> {
    match arm {
        Arm::Otherwise => read(certifier, goal).map(Some),
        Arm::PastKeys(keys) => certifier
            .scoped(|certifier| {
                for test in catch_all_tests(scrutinee, keys) {
                    certifier.refine(test, Term::intrinsic(Intrinsic::Bool(false)))?;
                }

                read(certifier, goal)
            })
            .map(Some),
        Arm::Literal(_) | Arm::Empty(_) => at_case(
            certifier,
            scrutinee,
            goal,
            (arm, binders),
            (&[], Indexed::default()),
            read,
        ),
        Arm::Generated(carrier) => certifier.scoped(|certifier| {
            let types = generated_types(carrier);
            counted(types.len(), binders)?;
            for (binder, type_) in binders.iter().zip(&types) {
                certifier.assume(binder, type_);
            }

            at_case(
                certifier,
                scrutinee,
                goal,
                (arm, binders),
                (&[], Indexed::default()),
                read,
            )
        }),
        Arm::Constructor { family, tag } => certifier.scoped(|certifier| {
            let at = certifier.induct_at(family)?;
            let signature = at
                .signature(certifier, tag)?
                .ok_or_else(|| Error::UndeclaredCase {
                    family: family.name,
                    tag: tag.clone(),
                })?;
            counted(signature.len(), binders)?;

            let mut cursor = signature.cursor();
            for binder in binders {
                let Entry { domain: field, .. } = cursor
                    .entry()
                    .expect("a signature as long as the arm's binders");
                certifier.assume(binder, &field);
                cursor.advance(Term::free_var(binder));
            }
            let targets = cursor.body().expect("a cursor past every entry");

            // Where the index equations clash no value of the scrutinee's type is this case, so no reduction takes the arm.
            let Invert::Solved { variables, fields } =
                solve_indices(certifier, &at.indices(), &family.indices, &targets, binders)?
            else {
                return Ok(None);
            };

            let indexed = Indexed {
                targets,
                variables,
                fields,
            };
            at_case(
                certifier,
                scrutinee,
                goal,
                (arm, binders),
                (&family.indices, indexed),
                read,
            )
        }),
    }
}

/// [`enter`] at an arm that stands for one value, its binders assumed and its indices solved.
fn at_case<'s, T>(
    certifier: &mut Certifier<'s>,
    scrutinee: &Term,
    goal: &Term,
    (arm, binders): (Arm<'_>, &[Free]),
    (actual, indexed): (&[Term], Indexed),
    read: impl FnOnce(&mut Certifier<'s>, &Term) -> Result<T, Error>,
) -> Result<Option<T>, Error> {
    let value = arm.value(binders).expect("an arm at a case has its value");
    if never_taken(certifier, scrutinee, &value, binders)? {
        return Ok(None);
    }

    let Indexed {
        targets,
        variables: mut solutions,
        fields,
    } = indexed;
    let mut assumed = Vec::new();
    let outcome = certifier.tried(|certifier| {
        assumed = assume_case_value(certifier, scrutinee, &value, &mut solutions)?;
        assumed.extend(fields.iter().cloned());
        bind_solutions(certifier, &solutions)?;
        assume_fields(certifier, &fields)?;

        read(
            certifier,
            &goal_at(goal, scrutinee, actual, &targets, &value),
        )
    });

    match outcome {
        Ok(read) => Ok(Some(read)),
        Err(refusal) => {
            unless_never_taken(certifier, refusal, &assumed, binders)?;
            Ok(None)
        }
    }
}

/// Refuse an arm entered over another count of binders than its case has.
fn counted(expected: usize, binders: &[Free]) -> Result<(), Error> {
    match expected == binders.len() {
        true => Ok(()),
        false => Err(Error::Arity {
            counted: Counted::ArmBinders,
            expected,
            actual: binders.len(),
        }),
    }
}
