//! The certifier over the restored prelude: the library judged from nothing coming out as its images hold it, its memos changing no verdict, a declared type typed at each value of a parameter, and no operand of an operation passed over but a proof.

use {
    super::*,
    crate::test_support::*,
    curios_cert::{Certifier, Making, Recheck, Refusal, convert, infer},
    curios_core::{
        Build, DEFAULT_BUDGET, Declarations, Entry, Exhaustion, Free, FuncType, Global, Intrinsic,
        Item, ItemRun, Nat, Quality, Reducer, Subterm, Telescope, Term, Totality,
        instantiate_qualities,
    },
    curios_unit::{
        Alongside, Certified, Filed, certify_declarations, lent_digest, part_digest,
        test_support::{doctored, refusals_of_chosen},
    },
    std::collections::BTreeSet,
};

/// Whether `unit`'s record says of `name` what `recheck`, which judged the unit, left it at: its signature, with the verdicts on it, its body, and whether judging its item withdrew an arm. A part that will not digest on either side is no agreement.
fn agrees(recheck: &Recheck, unit: Filed<'_>, name: &Global) -> bool {
    let alike = |body: bool| {
        matches!(
            (lent_digest(recheck, name, body), part_digest(unit, name, body)),
            (Ok(Some(judged)), Ok(Some(filed))) if judged == filed
        )
    };

    alike(false) && alike(true) && recheck.withdrew(name) == unit.certification.withdrew(name)
}

/// The library judged from nothing, over a map of what was judged and by the certifier's own crate alone, is what its images hold: each item as it is stored, and each name as its record files it.
///
/// A build believes the images, and which verdicts of an earlier build still hold is decided above the certifier (`curios_unit::certify_declarations`), so this answers over the library for what that walk lent its judgments and what it took from its helpers: a record that says what no judgment concluded and an item stored otherwise than it was judged each show here. What each record says was read is not compared, since nothing judged from nothing notes it. The images are made over no baseline, so it says nothing of a verdict kept from an earlier build, which `curios-pipeline`'s `tests::incremental_*` hold to the whole compile. A record forged of one name is told from the honest one, at the name.
#[test]
fn the_library_judged_from_nothing_is_what_its_images_hold() {
    with_prelude(|prelude| {
        let mut recheck = Recheck::default();
        for root in prelude {
            let unit = root.filed();
            let stated = recheck
                .judge(unit.declarations, Making::within(DEFAULT_BUDGET))
                .unwrap_or_else(|refused| panic!("the library is refused: {refused:?}"));
            let items = &unit.declarations.items;
            let restated = items
                .places()
                .filter(|place| {
                    ItemRun::identity(&items[*place]) != ItemRun::identity(&stated.items[*place])
                })
                .flat_map(|place| items.names(place))
                .collect::<Vec<_>>();
            assert_eq!(restated, [], "stored otherwise than judged");

            let names = items
                .places()
                .flat_map(|place| items.names(place))
                .collect::<Vec<_>>();
            let apart = names
                .iter()
                .filter(|name| !agrees(&recheck, unit, name))
                .collect::<Vec<_>>();
            assert!(apart.is_empty(), "filed otherwise than judged: {apart:?}");

            let honest = unit.certification;
            let ending = names
                .iter()
                .find(|name| honest.totality(name).is_some_and(Totality::is_total))
                .expect("the root holds a definition shown to end");
            let forgeries: [fn(Certified) -> Certified; 2] = [
                |certified| Certified {
                    totality: Totality::Partial,
                    ..certified
                },
                |certified| Certified {
                    withdrew: !certified.withdrew,
                    ..certified
                },
            ];
            for forge in forgeries {
                let certification = doctored(honest, ending, forge);
                let lying = Filed {
                    certification: &certification,
                    ..unit
                };
                assert!(!agrees(&recheck, lying, ending), "a forged record passed");
            }
        }
    });
}

/// Memoization is an evaluation strategy exactly as long as switching it off changes no *semantic* verdict. Each part below runs its share of the prelude's walk both ways and requires the verdicts alike wherever the memo-free walk reaches one.
///
/// **The relation is the memo decision's, exactly.** A term-keyed memo hit spends nothing and mints nothing, so a memo-free walk spends at least as much as the certifier: it may exhaust where the certifier answers, and a binder opened after a hit takes another identity in each; `curios-cert`'s `spend` module argues why that is the whole of what the design gives up. So what the memo-free walk exhausts on is set aside, with what reaches it, which that walk judges against a declaration it refused ([`resting_on_spent`]), and every other verdict must agree, the certifier's exhaustion among them, which a walk spending no less shares. Requiring the memo-free walk to finish everywhere would assert what the design gives up, and the library would be written to its budget.
///
/// The prelude is the subject because the property needs a large body of real terms to mean anything, and this is the only one the workspace has. It runs with the suite, since the memo decision rests on it and nothing else holds it, a part at a time, a `#[test]` each ([`memo_parity_in_parts`]): `/sys` whole in the first, and `/std`'s items in runs of equal weight ([`runs`]), each run judged both ways where the rest of the unit stands on the archive's record of it, which is the environment the whole walk gives it.
fn memo_parity_in(part: usize) {
    with_prelude(|prelude| {
        for (index, root) in prelude.iter().enumerate() {
            let globals = certified(&prelude[..index]);
            let declarations = root.core();
            let chosen = match index {
                0 if part == 0 => declarations.items.places().collect(),
                0 => continue,
                _ => runs(declarations, MEMO_PARTS.len()).swap_remove(part),
            };
            let walked = |memoized| {
                refusals_of_chosen(
                    declarations,
                    &chosen,
                    memoized,
                    DEFAULT_BUDGET,
                    &globals,
                    (root.filed(), root.places()),
                )
            };
            let memo_free = walked(false);
            let spent = resting_on_spent(declarations, &chosen, &memo_free);
            let judged = |verdicts: Vec<Refusal>| {
                verdicts
                    .into_iter()
                    .filter(|verdict| verdict.name.is_none_or(|name| !spent.contains(&name)))
                    .collect::<Vec<_>>()
            };
            assert_eq!(judged(walked(true)), judged(memo_free));
        }
    });
}

/// The names of the `chosen` items that `verdicts`, a walk's, say nothing of but that its budget ended: each it ended on, and each that reaches one of those, which is read against a declaration the walk refused.
fn resting_on_spent(
    declarations: &Declarations,
    chosen: &BTreeSet<usize>,
    verdicts: &[Refusal],
) -> BTreeSet<Global> {
    let mut spent = verdicts
        .iter()
        .filter(|verdict| verdict.error.is_exhausted())
        .filter_map(|verdict| verdict.name)
        .collect::<BTreeSet<_>>();
    if spent.is_empty() {
        return spent;
    }
    let items = chosen
        .iter()
        .map(|place| &declarations.items[*place])
        .map(|item| (item.declared_names(), item.reaches()))
        .collect::<Vec<_>>();
    loop {
        let known = spent.len();
        for (declared, reached) in &items {
            if declared
                .iter()
                .chain(reached)
                .any(|name| spent.contains(name))
            {
                spent.extend(declared);
            }
        }
        if spent.len() == known {
            return spent;
        }
    }
}

/// The places of `declarations`' items cut into `parts` runs in the order the module stores them, each as heavy as another to within one item. An item weighs the distinct nodes of its definitions' types and bodies, which what judging it costs grows with, and a run of neighbours keeps a part's walk among the declarations they read.
fn runs(declarations: &Declarations, parts: usize) -> Vec<BTreeSet<usize>> {
    let weighed = declarations
        .items
        .places()
        .map(|place| {
            let weight = declarations.items[place]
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
    let truth = |case: bool| Term::intrinsic(Intrinsic::Bool(case));

    match &**domain {
        Subterm::Intrinsic(Intrinsic::BoolType) => [false, true]
            .into_iter()
            .flat_map(|case| [truth(case), Term::negated(truth(!case))])
            .collect(),
        Subterm::Intrinsic(Intrinsic::NatType) => [0usize, 1]
            .into_iter()
            .flat_map(|case| {
                let literal = Term::intrinsic(Intrinsic::Nat(Nat::new(case)));
                let one = Term::intrinsic(Intrinsic::Nat(Nat::new(1usize)));
                let spelled = Term::intrinsic(Intrinsic::NatMul(literal.clone(), one));
                [literal, spelled]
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
            let (rechecked, lender) = certify_declarations(
                root.core(),
                DEFAULT_BUDGET,
                None,
                &globals,
                None,
                Alongside::default(),
            );
            assert!(
                rechecked.refusals().is_empty(),
                "{:?}",
                rechecked.refusals()
            );
            let mut certifier = Certifier::over(DEFAULT_BUDGET, &lender);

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

/// Each operand of a function of `/sys` that the type of its application states, by the function and the parameter: two applications apart in one are of two types, so nothing compares them and the sweep below asks nothing of it.
const STATED_BY_THE_TYPE: [&str; 15] = [
    "/sys/Bool/known_of_holds(b)",
    "/sys/Box/get(T)",
    "/sys/Box/new(T)",
    "/sys/Byte/below(a)",
    "/sys/Io/advance(R)",
    "/sys/Io/bind(B)",
    "/sys/Io/pure(T)",
    "/sys/Io/suspend(T)",
    "/sys/List/append(T)",
    "/sys/List/concat(T)",
    "/sys/List/fold(A)",
    "/sys/List/get(T)",
    "/sys/List/map(B)",
    "/sys/List/set(T)",
    "/sys/List/slice(T)",
];

/// Each operand two applications of a function of `/sys` may be apart in and still be one, by the function, the parameter and the sorts it leaves to its caller: the proof of a bound at every sort, and at `Prop` an element, a function into a proposition, and every operand of an application that is a proof itself.
const PASSED_OVER: [&str; 35] = [
    "/sys/Bool/known_of_holds(h)",
    "/sys/Box/new(v) at [Prop]",
    "/sys/Box/set(v) at [Prop]",
    "/sys/Byte/of_nat(ok)",
    "/sys/Bytes/get(ok)",
    "/sys/Bytes/slice(within)",
    "/sys/Flt/of_le_bytes(ok)",
    "/sys/Flt/to_int(ok)",
    "/sys/Flt/to_nat(ok)",
    "/sys/Int/div(ok)",
    "/sys/Int/rem(ok)",
    "/sys/Int/to_nat(ok)",
    "/sys/Io/pure(x) at [Prop]",
    "/sys/List/append(x) at [Prop]",
    "/sys/List/fold(T) at [Prop, Prop]",
    "/sys/List/fold(T) at [Type, Prop]",
    "/sys/List/fold(f) at [Prop, Prop]",
    "/sys/List/fold(f) at [Type, Prop]",
    "/sys/List/fold(init) at [Prop, Prop]",
    "/sys/List/fold(init) at [Type, Prop]",
    "/sys/List/fold(l) at [Prop, Prop]",
    "/sys/List/fold(l) at [Type, Prop]",
    "/sys/List/get(a) at [Prop]",
    "/sys/List/get(i) at [Prop]",
    "/sys/List/get(ok) at [Prop]",
    "/sys/List/get(ok) at [Type]",
    "/sys/List/map(f) at [Prop, Prop]",
    "/sys/List/map(f) at [Type, Prop]",
    "/sys/List/set(ok) at [Prop]",
    "/sys/List/set(ok) at [Type]",
    "/sys/List/set(x) at [Prop]",
    "/sys/List/slice(within) at [Prop]",
    "/sys/List/slice(within) at [Type]",
    "/sys/Nat/div(ok)",
    "/sys/Nat/rem(ok)",
];

/// Two applications of one function of `/sys`, apart in one operand, are one value only where that operand or the application is a proof: every function the root defines, at every assignment of the sorts it leaves open, each of its operands in turn standing at another variable of its type and the rest as they were. What converts is held to [`PASSED_OVER`] by name, so an operation declared later is asked of every operand it has, and one it lets go by is named here or fails.
///
/// **Each operand is a variable, and that is enough at every type an operation demands.** No type here is so narrow that its variables are one: two of `Bool`, of a list or of a description are apart, `{}` is demanded nowhere but beneath `Io`, and an element type is a variable too, never `{}`, at which two elements are one. A proposition is the one that identifies its own, which is what the list holds. Two applications apart in a type operand differ there alone, so a later operand is typed by the first of the two; conversion types neither side.
///
/// It fails where a row types an operand at a proposition, where a reader of a carrier's algebra takes an operation without one of its operands, and where the two walks that take an operation apart leave one out. It shows nothing of an operand that is a value, whose laws are each carrier's, and nothing of the one form with operands no declaration of `/sys` builds, a list literal that holds items.
#[test]
fn two_applications_of_an_operation_are_one_only_where_a_proof_sets_them_apart() {
    with_prelude(|prelude| {
        let declarations = prelude[0].core();
        let globals = certified(&prelude[..0]);
        let (rechecked, lender) = certify_declarations(
            declarations,
            DEFAULT_BUDGET,
            None,
            &globals,
            None,
            Alongside::default(),
        );
        assert!(
            rechecked.refusals().is_empty(),
            "{:?}",
            rechecked.refusals()
        );
        let mut certifier = Certifier::over(DEFAULT_BUDGET, &lender);
        let opened = |telescope: &Telescope<Term>, operands: &[Term]| {
            telescope.open(&operands.iter().collect::<Vec<_>>())
        };
        let (mut stated, mut passed_over) = (BTreeSet::new(), BTreeSet::new());

        for definition in declarations.items.iter().flat_map(Item::definitions) {
            let name = definition.name.faithful();
            let universes = &definition.universe_context;
            for sorts in Quality::assignments(universes.quality_count) {
                let type_ = instantiate_qualities(&definition.type_, &sorts);
                let Subterm::FuncType(FuncType { telescope }) = &*type_ else {
                    continue;
                };
                let body = instantiate_qualities(&definition.body, &sorts);
                let Subterm::Func(function) = &*body else {
                    panic!("`{name}` is written as a function");
                };

                certifier.restore_budget();
                certifier.assume_universes(universes);
                let (mut operands, mut others) = (Vec::new(), Vec::new());
                let mut cursor = telescope.cursor();
                while let Some(Entry { hint, domain, .. }) = cursor.entry() {
                    let [operand, other] = [(); 2].map(|()| {
                        let local = certifier.read(|reader| reader.fresh(hint));
                        certifier.assume(&local, &domain);
                        Term::free_var(&local)
                    });
                    cursor.advance(operand.clone());
                    operands.push(operand);
                    others.push(other);
                }

                let result = opened(telescope, &operands);
                let application = opened(&function.telescope, &operands);
                for (position, hint) in telescope.hints().into_iter().enumerate() {
                    let hint = hint.expect("a parameter of `/sys` is named");
                    let operand = format!("{name}({hint})");
                    let mut apart = operands.clone();
                    apart[position] = others[position].clone();
                    if opened(telescope, &apart) != result {
                        stated.insert(operand);
                        continue;
                    }

                    certifier.restore_budget();
                    let one = convert(
                        &mut certifier,
                        &result,
                        &application,
                        &opened(&function.telescope, &apart),
                    )
                    .unwrap_or_else(|error| panic!("{operand} at {sorts:?}: {error:?}"));
                    if one {
                        passed_over.insert(match sorts.is_empty() {
                            true => operand,
                            false => format!("{operand} at {sorts:?}"),
                        });
                    }
                }
            }
        }

        assert_eq!(stated, BTreeSet::from(STATED_BY_THE_TYPE.map(String::from)));
        assert_eq!(passed_over, BTreeSet::from(PASSED_OVER.map(String::from)));
    });
}
