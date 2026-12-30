//! A `/sys` declaration's types, read off core's table.
//!
//! [`projection`] builds an entry's node over core variables, one per parameter, asks `Intrinsic::signature` what the node demands and produces, and reads the answer back as surface terms. Nothing here knows an operation: the walk is the table's, and the read-back is one rule per term former a signature states a type in.
//!
//! **Plicity is read off the row as well.** A type operand is one a call leaves to be inferred, and every other operand is written — except in a former, whose type operand is the one thing a reader writes, `List(Nat)`.
//!
//! **A bound is a type like any other**, core's own function type of the decision: for any family of propositions over `Bool`, its value at the decision from its value at `true`. A declaration here states it as the row does and names nothing to say it, so what a program is asked instead, the claim that the decision holds, is `/std`'s to state (`/std/internal/known_of_holds`).

use {
    super::{applied, fn_over, intrinsic, name, prop, sort, type_, unit},
    curios_common::Plicity,
    curios_core::{Build, Entry, Operand, Produced},
    curios_surface::{FuncTypeParam, Intrinsic, Slot, Subterm, Term},
};

/// What the table says of one node: each parameter's plicity and type, in the parameters' order, and the result.
pub struct Projection {
    pub params: Vec<(Plicity, Term)>,
    pub output: Term,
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

/// The variable a name in scope at `position` is read over.
fn placed(position: usize) -> curios_core::Term {
    curios_core::Term::var(curios_core::Var::free(curios_core::Free::local(
        position as u64,
        None,
    )))
}

/// A type the table states, as the surface term a declaration would write, `names` being the words of the variables it is read over: an intrinsic node over its operands read the same way, a name by its word, a function type under the words its row gives its binders, and a call of a function written out as what it answers.
fn read(names: &[Option<&str>], term: &curios_core::Term) -> Option<Term> {
    Some(match &**term {
        curios_core::Subterm::Intrinsic(node) => intrinsic(
            node.try_map(&mut |operand| read(names, operand).ok_or(()))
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
            head: read(names, head)?,
            arms: vec![
                curios_surface::MatrixArm::of(
                    curios_surface::MatchPattern::Bool(true),
                    read(names, true_case)?,
                ),
                curios_surface::MatrixArm::of(
                    curios_surface::MatchPattern::Bool(false),
                    read(names, false_case)?,
                ),
            ],
        })
        .into(),
        curios_core::Subterm::Var(var) => {
            let index = var.as_free()?.index();
            name((*names.get(usize::try_from(index).ok()?)?)?)
        }
        curios_core::Subterm::Apply(curios_core::Apply { head, arguments }) => {
            let handed = arguments.iter().map(|argument| &argument.term);
            match &**head {
                curios_core::Subterm::Func(curios_core::Func { telescope }) => {
                    read(names, &telescope.open(&handed.collect::<Vec<_>>()))?
                }
                _ => applied(
                    read(names, head)?,
                    handed
                        .map(|argument| read(names, argument))
                        .collect::<Option<_>>()?,
                ),
            }
        }
        curios_core::Subterm::FuncType(curios_core::FuncType { telescope }) => {
            let mut names = names.to_vec();
            let mut params = Vec::new();
            let mut cursor = telescope.cursor();
            while let Some(Entry {
                mark, hint, domain, ..
            }) = cursor.entry()
            {
                params.push(FuncTypeParam {
                    plicity: mark,
                    binder: hint.map(|hint| Slot::of((), Some(hint.into()))),
                    type_: read(&names, &domain)?,
                });
                cursor.advance(placed(names.len()));
                names.push(hint);
            }

            Subterm::FuncType(curios_surface::FuncType {
                params,
                output: read(&names, &cursor.body()?)?,
            })
            .into()
        }
        curios_core::Subterm::TupleType(tuple) if tuple.telescope.is_empty() => unit(),
        curios_core::Subterm::Sort(curios_core::Sort { quality, level: _ }) => match quality {
            curios_core::Quality::Type => type_(),
            curios_core::Quality::Prop => prop(),
            _ => return None,
        },
        _ => return None,
    })
}

/// What core's table says of `node`, whose operands are the parameters `params` names. `None` where an operand is not a bare parameter, or where the table states a type this reads no rule for.
pub fn projection(params: &[&str], node: &Intrinsic) -> Option<Projection> {
    // The node over core variables: one local per parameter, at the parameter's position.
    let over_variables = node
        .try_map(&mut |operand| parameter(params, operand).map(placed).ok_or(()))
        .ok()?;
    let signature = over_variables.signature();
    let former = matches!(signature.produced, Produced::Sort);
    let names = params.iter().copied().map(Some).collect::<Vec<_>>();

    let mut telescope = params.iter().map(|_| None).collect::<Vec<_>>();
    for (operand, demand) in over_variables
        .operands()
        .into_iter()
        .zip(&signature.operands)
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
            Operand::At(demanded) => (Plicity::Explicit, read(&names, demanded)?),
            Operand::Function { domains, codomain } => (
                Plicity::Explicit,
                fn_over(
                    domains
                        .iter()
                        .map(|domain| read(&names, domain))
                        .collect::<Option<_>>()?,
                    read(&names, codomain)?,
                ),
            ),
        };
        *telescope.get_mut(index)? = Some(entry);
    }
    let output = match &signature.produced {
        Produced::Sort => type_(),
        Produced::Fixed(produced) => read(&names, produced)?,
    };

    Some(Projection {
        params: telescope.into_iter().collect::<Option<_>>()?,
        output,
    })
}
