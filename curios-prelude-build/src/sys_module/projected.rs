//! A `/sys` declaration's types, read off core's table.
//!
//! [`projection`] builds an entry's node over core variables, one per parameter, asks `Intrinsic::signature` what the node demands and produces, and reads the answer back as surface terms. Nothing here knows an operation: the walk is the table's, and the read-back is one rule per term former a signature states a type in.
//!
//! **Plicity is read off the row as well.** A type operand is one a call leaves to be inferred, a proof is one the elaborator discharges, and every other operand is written — except in a former, whose type operand is the one thing a reader writes, `List(Nat)`.
//!
//! A bound is stated as `Holds` of the decision the row says it is of (`Signature::decision`), over the nodes the row states it in, `Holds(Nat/lt(i, Bytes/length(b)))`, and not through the `/sys` wrappers a caller's guard is written with. The bound itself, which the row states in core's own function types, is no type a declaration writes. A case equation answers its scrutinee's reduct, which is those nodes (`documentation/design/soundness/case-equations-and-their-key.md`), so a guard discharges the bound either way.

use {
    super::{applied, fn_over, intrinsic, name, sort, type_, unit},
    curios_common::{Plicity, Qualifier, SyntaxRegistry},
    curios_core::{Build, Operand, Produced},
    curios_surface::{Intrinsic, Name, Subterm, Term},
};

/// What the table says of one node: each parameter's plicity and type, in the parameters' order, and the result.
pub struct Projection {
    pub params: Vec<(Plicity, Term)>,
    pub output: Term,
    /// The decision the node's bound is of, where it states one, and the parameter that proves it, by position: none where the node hands the bound back.
    pub bound: Option<(Term, Option<usize>)>,
}

/// The parameter a bare name operand is, by position.
fn parameter(params: &[&str], operand: &Term) -> Option<usize> {
    match &**operand {
        Subterm::Name(name) if name.is_single() && !name.is_abs() => {
            params.iter().position(|param| *param == name.head())
        }
        _ => None,
    }
}

pub fn absolute(qualifier: &Qualifier) -> Term {
    Subterm::Name(Name::new(true, *qualifier)).into()
}

/// A type or a decision the table states, as the surface term a declaration would write: an intrinsic node over its operands read the same way, and a parameter by its name.
fn read(params: &[&str], term: &curios_core::Term) -> Option<Term> {
    Some(match &**term {
        curios_core::Subterm::Intrinsic(node) => intrinsic(
            node.try_map(&mut |operand| read(params, operand).ok_or(()))
                .ok()?,
        ),
        curios_core::Subterm::Match(curios_core::Match {
            head,
            cases:
                curios_core::Cases::Bool {
                    false_case,
                    true_case,
                },
            ..
        }) => Subterm::Match(curios_surface::Match {
            head: read(params, head)?,
            arms: vec![
                curios_surface::MatrixArm::of(
                    curios_surface::MatchPattern::Bool(true),
                    read(params, true_case)?,
                ),
                curios_surface::MatrixArm::of(
                    curios_surface::MatchPattern::Bool(false),
                    read(params, false_case)?,
                ),
            ],
        })
        .into(),
        curios_core::Subterm::Var(var) => {
            let index = var.as_free()?.index();
            name(params.get(usize::try_from(index).ok()?)?)
        }
        curios_core::Subterm::TupleType(tuple) if tuple.telescope.is_empty() => unit(),
        curios_core::Subterm::Sort(curios_core::Sort {
            quality: curios_core::Quality::Type,
            level: _,
        }) => type_(),
        _ => return None,
    })
}

/// What core's table says of `node`, whose operands are the parameters `params` names. `None` where an operand is not a bare parameter, or where the table states a type this reads no rule for.
pub fn projection(
    params: &[&str],
    node: &Intrinsic,
    syntax: &SyntaxRegistry,
) -> Option<Projection> {
    // The node over core variables: one local per parameter, at the parameter's position.
    let placed = node
        .try_map(&mut |operand| {
            parameter(params, operand)
                .map(|index| {
                    curios_core::Term::var(curios_core::Var::free(curios_core::Free::local(
                        index as u64,
                        None,
                    )))
                })
                .ok_or(())
        })
        .ok()?;
    let signature = placed.signature();
    let former = matches!(signature.produced, Produced::Sort);
    let decision = match &signature.decision {
        Some(decision) => Some(read(params, decision)?),
        None => None,
    };
    let holds = |decision: &Term| {
        applied(
            absolute(&syntax.proof.holds.qualifier()),
            vec![decision.clone()],
        )
    };
    let slot = placed.bound_slot();
    let mut proof = None;

    let mut telescope = params.iter().map(|_| None).collect::<Vec<_>>();
    for (at, (operand, demand)) in placed
        .operands()
        .into_iter()
        .zip(&signature.operands)
        .enumerate()
    {
        let curios_core::Subterm::Var(var) = &**operand else {
            return None;
        };
        let index = usize::try_from(var.as_free()?.index()).ok()?;
        let entry = match demand {
            Operand::IsType => (
                match former {
                    true => Plicity::Explicit,
                    false => Plicity::Implicit,
                },
                sort(),
            ),
            Operand::At(demanded) => match decision.as_ref().filter(|_| slot == Some(at)) {
                Some(decision) => {
                    proof = Some(index);
                    (Plicity::Implicit, holds(decision))
                }
                None => (Plicity::Explicit, read(params, demanded)?),
            },
            Operand::Function { domains, codomain } => (
                Plicity::Explicit,
                fn_over(
                    domains
                        .iter()
                        .map(|domain| read(params, domain))
                        .collect::<Option<_>>()?,
                    read(params, codomain)?,
                ),
            ),
        };
        *telescope.get_mut(index)? = Some(entry);
    }
    let output = match (&signature.produced, &decision, proof) {
        (Produced::Sort, ..) => type_(),
        (Produced::Fixed(_), Some(decision), None) => holds(decision),
        (Produced::Fixed(produced), ..) => read(params, produced)?,
    };

    Some(Projection {
        params: telescope.into_iter().collect::<Option<_>>()?,
        output,
        bound: decision.map(|decision| (decision, proof)),
    })
}
