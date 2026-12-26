//! The certifier over the restored prelude: its memos changing no verdict, and a declared type typed at each value of a parameter.

use {
    super::*,
    crate::test_support::*,
    curios_cert::{Alongside, Refusal, certify_definitions, infer, test_support::*},
    curios_core::{
        Build, DEFAULT_BUDGET, Definitions, Entry, Exhaustion, Free, FuncType, Intrinsic, Item,
        Nat, Quality, Reducer, Subterm, Telescope, Term, instantiate_qualities,
    },
    curios_module::SYNTAX,
    std::collections::BTreeSet,
};

/// Memoization is an evaluation strategy exactly as long as switching it off changes no *semantic* verdict. Each part below runs its share of the prelude's walk both ways and requires the verdicts alike wherever the memo-free walk reaches one.
///
/// **The relation is the memo decision's, exactly.** A term-keyed memo hit spends nothing and mints nothing, so a memo-free walk spends at least as much as the certifier: it may exhaust where the certifier answers, and a binder opened after a hit takes another identity in each; `curios-cert`'s `spend` module argues why that is the whole of what the design gives up. So what the memo-free walk exhausts on is set aside, and every other verdict must agree, the certifier's exhaustion among them, which a walk spending no less shares. Requiring the memo-free walk to finish everywhere would assert what the design gives up, and the library would be written to its budget.
///
/// The prelude is the subject because the property needs a large body of real terms to mean anything, and this is the only one the workspace has. It runs with the suite, since the memo decision rests on it and nothing else holds it, a part at a time, a `#[test]` each ([`memo_parity_in_parts`]): `/sys` whole in the first, and `/std`'s items in runs of equal weight ([`runs`]), each run judged both ways where the rest of the unit stands on the archive's record of it, which is the environment the whole walk gives it.
fn memo_parity_in(part: usize) {
    with_prelude(|prelude| {
        for (index, root) in prelude.iter().enumerate() {
            let globals = certified(&prelude[..index]);
            let definitions = root.core();
            let chosen = match index {
                0 if part == 0 => definitions.items.places().collect(),
                0 => continue,
                _ => runs(definitions, MEMO_PARTS.len()).swap_remove(part),
            };
            let walked = |memoized| {
                refusals_of_chosen(
                    definitions,
                    &chosen,
                    memoized,
                    DEFAULT_BUDGET,
                    &globals,
                    (root.filed(), root.places()),
                    SYNTAX,
                )
            };
            let memo_free = walked(false);
            let spent = memo_free
                .iter()
                .filter(|verdict| verdict.error.is_exhausted())
                .map(|verdict| verdict.name)
                .collect::<Vec<_>>();
            let judged = |verdicts: Vec<Refusal>| {
                verdicts
                    .into_iter()
                    .filter(|verdict| !spent.contains(&verdict.name))
                    .collect::<Vec<_>>()
            };
            assert_eq!(judged(walked(true)), judged(memo_free));
        }
    });
}

/// The places of `definitions`' items cut into `parts` runs in the order the module stores them, each as heavy as another to within one item. An item weighs the distinct nodes of its definitions' types and bodies, which what judging it costs grows with, and a run of neighbours keeps a part's walk among the declarations they read.
fn runs(definitions: &Definitions, parts: usize) -> Vec<BTreeSet<usize>> {
    let weighed = definitions
        .items
        .places()
        .map(|place| {
            let weight = definitions.items[place]
                .definitions()
                .iter()
                .map(|definition| {
                    definition.type_.distinct_nodes() + definition.body.distinct_nodes()
                })
                .sum::<usize>();
            (place, weight.max(1))
        })
        .collect::<Vec<_>>();
    let total = weighed
        .iter()
        .map(|(_, weight)| weight)
        .sum::<usize>()
        .max(1);
    let mut runs = vec![BTreeSet::new(); parts];
    let mut before = 0;
    for (place, weight) in weighed {
        runs[((before + weight / 2) * parts / total).min(parts - 1)].insert(place);
        before += weight;
    }

    runs
}

/// One `#[test]` per part [`memo_parity_in`] judges, and the number of runs [`runs`] cuts `/std` into, declared from one list so the two cannot disagree.
macro_rules! memo_parity_in_parts {
    ($($part:ident),* $(,)?) => {
        const MEMO_PARTS: &[&str] = &[$(stringify!($part)),*];

        $(
            #[test]
            fn $part() {
                let part = MEMO_PARTS
                    .iter()
                    .position(|name| *name == stringify!($part))
                    .expect("a part is one of the list it is declared in");

                memo_parity_in(part);
            }
        )*
    };
}

memo_parity_in_parts! {
    the_first_part_of_the_prelude_is_judged_alike_without_memos,
    the_second_part_of_the_prelude_is_judged_alike_without_memos,
    the_third_part_of_the_prelude_is_judged_alike_without_memos,
    the_fourth_part_of_the_prelude_is_judged_alike_without_memos,
    the_fifth_part_of_the_prelude_is_judged_alike_without_memos,
    the_sixth_part_of_the_prelude_is_judged_alike_without_memos,
    the_seventh_part_of_the_prelude_is_judged_alike_without_memos,
    the_eighth_part_of_the_prelude_is_judged_alike_without_memos,
    the_ninth_part_of_the_prelude_is_judged_alike_without_memos,
    the_tenth_part_of_the_prelude_is_judged_alike_without_memos,
    the_eleventh_part_of_the_prelude_is_judged_alike_without_memos,
    the_twelfth_part_of_the_prelude_is_judged_alike_without_memos,
    the_thirteenth_part_of_the_prelude_is_judged_alike_without_memos,
    the_fourteenth_part_of_the_prelude_is_judged_alike_without_memos,
    the_fifteenth_part_of_the_prelude_is_judged_alike_without_memos,
    the_sixteenth_part_of_the_prelude_is_judged_alike_without_memos,
}

/// The closed values a parameter at `domain`, reduced, is put at: both cases of a `Bool` and the first two of a `Nat`, each as its literal and as a spelling that computes to it and is no value as it stands. None for a parameter at any other type.
fn values_at(domain: &Term) -> Vec<Term> {
    let spelled = |literal: Term, identity: fn(Term) -> Intrinsic| {
        [literal.clone(), Term::intrinsic(identity(literal))]
    };

    match &**domain {
        Subterm::Intrinsic(Intrinsic::BoolType) => [false, true]
            .into_iter()
            .flat_map(|case| {
                spelled(Term::intrinsic(Intrinsic::Bool(case)), |literal| {
                    Intrinsic::BoolXor(literal, Term::intrinsic(Intrinsic::Bool(false)))
                })
            })
            .collect(),
        Subterm::Intrinsic(Intrinsic::NatType) => [0usize, 1]
            .into_iter()
            .flat_map(|case| {
                spelled(Term::intrinsic(Intrinsic::Nat(Nat::new(case))), |literal| {
                    Intrinsic::NatMul(literal, Term::intrinsic(Intrinsic::Nat(Nat::new(1usize))))
                })
            })
            .collect(),
        _ => Vec::new(),
    }
}

/// Each parameter's type as `telescope` states it, the parameters before it standing as binders of this walk's own.
fn domains(telescope: &Telescope<Term>) -> Vec<Term> {
    let mut cursor = telescope.cursor();
    let mut domains = Vec::new();
    while let Some(Entry { hint, domain, .. }) = cursor.entry() {
        let index = domains.len() as u64;
        domains.push(domain);
        cursor.advance(Term::free_var(&Free::local(index, hint)));
    }

    domains
}

/// The function type `telescope` states with its parameter at `position` standing at `value` and that binder gone: every other parameter under its mark, typed as the parameters before it and `value` leave it.
fn at_a_value(telescope: &Telescope<Term>, position: usize, value: &Term) -> Term {
    let mut cursor = telescope.cursor();
    let mut kept = Vec::new();
    let mut kept_proofs = Vec::new();

    for (index, proof) in telescope.proofs().into_iter().enumerate() {
        let Entry {
            mark, hint, domain, ..
        } = cursor.entry().expect("a telescope has an entry a mark");
        if index == position {
            cursor.advance(value.clone());
            continue;
        }
        // Bound again where the type is rebuilt, so the index is this walk's alone.
        let binder = Free::local(index as u64, hint);
        cursor.advance(Term::free_var(&binder));
        kept.push((mark, binder, domain));
        kept_proofs.push(proof);
    }
    let result = cursor.body().expect("a cursor past every entry");

    Subterm::FuncType(FuncType {
        telescope: Telescope::build_marked(kept, result).with_proofs(&kept_proofs),
    })
    .into()
}

/// What the certifier types at a variable it types at every value put in that variable's place: every declared type of the prelude, at each closed value of each of its `Bool` and `Nat` parameters ([`values_at`]), is typed by the certifier that accepted its root.
///
/// The elaborator writes such a type wherever it derives one — a `let` it leaves unannotated, a lambda's domain, a match's goal — and types none of them, so a declared type the certifier refuses at a value is a program it refuses after the elaborator accepted it. A refusal for the budget is no violation: the instance is one a compilation affords or does not.
///
/// **Over the prelude it holds what is written later, and shows nothing of the rule.** With the certifier typing every arm, one under a scrutinee that already is another case among them, it reports no instance either: no declared type of the prelude holds an arm that rests on a parameter's case. The programs known to break the property are `curios`'s `tests::matching::instance`, and the arm rule's own fixtures are `curios-cert`'s.
#[test]
fn the_certifier_types_a_declared_type_at_each_value_of_a_parameter() {
    with_prelude(|prelude| {
        let mut typed = 0usize;
        let mut refused = Vec::new();

        for (index, root) in prelude.iter().enumerate() {
            let globals = certified(&prelude[..index]);
            let (rechecked, mut certifier) = certify_definitions(
                root.core(),
                DEFAULT_BUDGET,
                None,
                &globals,
                None,
                Alongside::default(),
                SYNTAX,
            );
            assert!(
                rechecked.refusals().is_empty(),
                "{:?}",
                rechecked.refusals()
            );

            for definition in root.core().items.iter().flat_map(Item::definitions) {
                let Subterm::FuncType(FuncType { telescope }) = &*definition.type_ else {
                    continue;
                };
                for (position, domain) in domains(telescope).into_iter().enumerate() {
                    certifier.restore_budget();
                    let Ok(domain) = certifier.reduce(domain) else {
                        continue;
                    };
                    for value in values_at(&domain) {
                        let instance = at_a_value(telescope, position, &value);
                        // At each sort the declaration leaves to its caller, as the walk that certified it judges it.
                        let universes = &definition.universe_context;
                        for sorts in Quality::assignments(universes.quality_count) {
                            certifier.restore_budget();
                            certifier.assume_universes(universes);
                            typed += 1;
                            match infer(&mut certifier, &instantiate_qualities(&instance, &sorts)) {
                                Ok(_) => {}
                                Err(error) if error.is_exhausted() => {}
                                Err(error) => refused.push(format!(
                                    "{} at {value:?} in place of parameter {}: {error:?}",
                                    definition.name.faithful(),
                                    position + 1,
                                )),
                            }
                        }
                    }
                }
            }
        }

        assert!(
            refused.is_empty(),
            "{} of {typed} instances refused:\n{}",
            refused.len(),
            refused.join("\n"),
        );
    });
}
