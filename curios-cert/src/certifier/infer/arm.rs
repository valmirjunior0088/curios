//! Entering an arm of an elimination: what is in force in it, the goal its body is read at, and whether it is an arm at all.
//!
//! **One statement, with two readers.** The rule that checks an arm ([`check`](super::check), through `check_cases`) and a reader of the finished term ([`Reader::arm`](crate::Reader::arm)) enter it here and nowhere else, so the second cannot stand under less than the first did: a term's type depends on where it stands, and a reader that put the pieces together itself would read an arm's body under what it remembered to put there.
//!
//! **Nothing of termination is here.** What an arm establishes of a size grades a call, which only the check records; it adds that around the body it checks (`Certifier::arm_graded`), and a reader of a finished term has no way to.

use {
    super::eliminate::{
        assume_case_value, bind_solutions, case_value, computes_to_another_case, never_taken,
        unless_never_taken,
    },
    crate::{Certifier, Counted, Error},
    curios_core::{
        Atom, Build, Carrier, Entry, Free, InductType, Intrinsic, Keys, Nat, Telescope, Term,
        goal_at,
    },
    curios_num::Binary,
    curios_rules::{Invert, catch_all_tests, solve_indices},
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

/// What a case's index equations settled before its value is put in force: the targets its constructor aims at, the variables they solved, the type each solution stands at already ([`standing`]) and the field reads they equated.
#[derive(Default)]
struct Indexed {
    targets: Vec<Term>,
    variables: Vec<(Free, Term)>,
    standing: Vec<Option<Term>>,
    fields: Vec<(Term, Term)>,
}

/// The type each of `solutions` stands at already, where it is one of `actuals`, the indices the scrutinee's type writes: its entry of `indices`, the family's telescope at the scrutinee's parameters, opened at the indices before it.
fn standing(
    indices: &Telescope<()>,
    actuals: &[Term],
    solutions: &[(Free, Term)],
) -> Vec<Option<Term>> {
    let mut cursor = indices.cursor();
    let mut entries = Vec::with_capacity(actuals.len());
    for actual in actuals {
        let Entry { domain, .. } = cursor
            .entry()
            .expect("a family's type writes one index an entry");
        entries.push((actual, domain));
        cursor.advance(actual.clone());
    }

    solutions
        .iter()
        .map(|(_, solution)| {
            let entry = entries.iter().find(|(actual, _)| *actual == solution);

            entry.map(|(_, type_)| type_.clone())
        })
        .collect()
}

/// Who enters an arm.
#[derive(Clone, Copy, PartialEq, Eq)]
pub enum Entering {
    /// The check of the arm, which types each value the case's index equations solve a variable to.
    Check,
    /// A reader of the checked arm, which types none of those. It may read a function's parameter as what the function is applied to, where the check typed the parameter, and what names a value matched around may by value be no term: `g(xs, cons(k, _))` for `g(xs, v)`. `withdrew` says that the arm may be one the check withdrew.
    Read { withdrew: bool },
}

/// Run `read` in the arm `arm` of an elimination of `scrutinee` at `goal`, both by value, with the arm's `binders` assumed and everything the arm knows in force, handing it the goal its body is read at. `None` where no value takes the arm, and `read` is not run or its refusal is withdrawn ([`unless_never_taken`]).
///
/// - **At a case**, the scrutinee is the case's value ([`assume_case_value`]) and the indices its constructor aims at are the scrutinee's own.
/// - **Past a dispatch's keys**, each key's test failed ([`catch_all_tests`]).
/// - **At every constructor with no arm**, nothing is known that was not.
///
/// `entering` says who enters. Where a reader says that the arm may be one the check withdrew, as the walk noted of the item it reads, an arm at a case is asked before it is entered ([`is_withdrawn`]). The check asks nothing, its refusal telling it.
pub fn enter<'s, T>(
    certifier: &mut Certifier<'s>,
    scrutinee: &Term,
    goal: &Term,
    arm: Arm<'_>,
    binders: &[Free],
    entering: Entering,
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
            entering,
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
                entering,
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

            let standing = standing(&at.indices(), &family.indices, &variables);
            let indexed = Indexed {
                targets,
                variables,
                standing,
                fields,
            };
            at_case(
                certifier,
                scrutinee,
                goal,
                (arm, binders),
                (&family.indices, indexed),
                entering,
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
    entering: Entering,
    read: impl FnOnce(&mut Certifier<'s>, &Term) -> Result<T, Error>,
) -> Result<Option<T>, Error> {
    let value = arm.value(binders).expect("an arm at a case has its value");
    if never_taken(certifier, scrutinee, &value, binders)? {
        return Ok(None);
    }

    let Indexed {
        targets,
        variables: mut solutions,
        standing,
        fields,
    } = indexed;
    if entering == (Entering::Read { withdrew: true })
        && certifier.on_a_whole_budget(|certifier| {
            is_withdrawn(certifier, (scrutinee, &value), &solutions, &fields, binders)
        })?
    {
        return Ok(None);
    }

    // The type a constructor's value has at its case, which binds the scrutinee with nothing typed again: its family at the parameters the scrutinee's type states, each typed where that type was, and at the targets its constructor aims at.
    let case = match arm {
        Arm::Constructor { family, .. } => Some(Term::induct_type_at(
            family.name,
            family.universes.clone(),
            family.params.clone(),
            targets.clone(),
        )),
        _ => None,
    };
    let mut assumed = Vec::new();
    let outcome = certifier.tried(|certifier| {
        assumed = assume_case_value(certifier, scrutinee, &value, &mut solutions)?;
        assumed.extend(fields.iter().cloned());
        bind_solutions(
            certifier,
            &solutions,
            &standing,
            &fields,
            entering,
            case.as_ref(),
        )?;

        read(
            certifier,
            &goal_at(goal, scrutinee, actual, &targets, &value),
        )
    });

    match outcome {
        Ok(read) => Ok(Some(read)),
        Err(refusal) => {
            unless_never_taken(certifier, refusal, &assumed, binders)?;
            certifier.withdrew_an_arm();
            Ok(None)
        }
    }
}

/// Whether the arm at `value` of an elimination of `scrutinee` is one its check withdrew the refusal of ([`unless_never_taken`]), by the computation that withdrew it: the equations the arm assumes, read with its bracket closed, one of them another case than it states.
///
/// **It answers for every arm the check withdrew, and may answer for one the check typed**, which no reduction takes either: nothing reads such an arm, so it is left out as rightly.
///
/// **Asked on a whole budget of its own** ([`Certifier::on_a_whole_budget`]), since the check computed within one what withdrew the arm. An arm the check typed was asked nothing, so its scrutinee may outrun a budget here for the first time, and that is refused: read without an answer, the arm would be taken as typed.
fn is_withdrawn(
    certifier: &mut Certifier,
    (scrutinee, value): (&Term, &Term),
    solutions: &[(Free, Term)],
    fields: &[(Term, Term)],
    binders: &[Free],
) -> Result<bool, Error> {
    let mut solutions = solutions.to_vec();
    let mut assumed = certifier
        .scoped(|certifier| assume_case_value(certifier, scrutinee, value, &mut solutions))?;
    assumed.extend(fields.iter().cloned());

    computes_to_another_case(certifier, &assumed, binders)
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
