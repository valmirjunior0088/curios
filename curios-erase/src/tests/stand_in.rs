//! The stand-ins erasure puts for what it does not compute: a proof's withheld body, a decided bound's stand-in, and a function stand-in at a slot of function type.

use {
    crate::eraser::test_support::*,
    crate::test_support::*,
    crate::*,
    curios_cert::{Alongside, Certifier, Globals, certify_declarations},
    curios_common::Qualifier,
    curios_core::{Build, DEFAULT_BUDGET, test_support::BuildMatch},
};

/// Erasure's reader is handed no proof's body either: the certifier it reads through defines a definition marked a proof as unfolding to nothing, so a reduction leaves its name standing, and the definition beside it to its body.
#[test]
fn a_proofs_body_is_withheld_from_erasures_reader() {
    let p = fresh(Some("P"));
    let proof = fresh(Some("p"));
    let curios_core::Item::Def(lemma) = definition(
        "lemma",
        curios_core::Term::func_type(
            [
                (p, curios_core::Term::prop()),
                (proof, curios_core::Term::free_var(&p)),
            ],
            curios_core::Term::free_var(&p),
        ),
        curios_core::Term::func(
            [
                (p, curios_core::Term::prop()),
                (proof, curios_core::Term::free_var(&p)),
            ],
            curios_core::Term::free_var(&proof),
        ),
    ) else {
        unreachable!("a fixture's definition is a `let`")
    };
    let unit = module(
        vec![
            curios_core::Item::Def(Box::new(curios_core::Definition {
                proof: true,
                ..*lemma
            })),
            definition(
                "two",
                curios_core::Term::intrinsic(curios_core::Intrinsic::NatType),
                nat_lit(2),
            ),
        ],
        nat_lit(0),
    )
    .declarations;

    let globals = Globals::default();
    let (rechecked, lender) = certify_declarations(
        &unit,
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
    Certifier::over(DEFAULT_BUDGET, &lender).read(|reader| {
        assert_eq!(reader.head(&reference("lemma")), Ok(reference("lemma")));
        assert_eq!(reader.head(&reference("two")), Ok(nat_lit(2)));
    });
}

/// A bound a computation decides: the definition `H`, with `H(b)` a match on `b` whose arms are the proposition `Top`; `H(c)`, with `c` a recursion on a `Nat` of two hundred thousand steps; and its proof `Top/qed()`.
fn decided_bound() -> ([curios_core::Item; 2], curios_core::Term, curios_core::Term) {
    let (b, pred, k, walk) = (
        fresh(Some("b")),
        fresh(Some("pred")),
        fresh(Some("k")),
        fresh(Some("walk")),
    );
    let bool_type = curios_core::Term::intrinsic(curios_core::Intrinsic::BoolType);
    let nat_type = curios_core::Term::intrinsic(curios_core::Intrinsic::NatType);
    let top = curios_core::Term::induct_type(
        nominal("Top"),
        Vec::<curios_core::Term>::new(),
        Vec::<curios_core::Term>::new(),
    );
    // walk(k) = match k | 0 => true | pred + 1 => walk(pred) end, whose recursion descends
    let walks = curios_core::RecItem::new(vec![(
        walk,
        curios_core::Definition {
            name: curios_core::Global::Authored(Qualifier::from(["walk"])),
            kind: curios_core::DefinitionKind::Authored,
            universe_context: curios_core::UniverseContext::empty(),
            proof: false,
            value_sort: None,
            type_: curios_core::Term::func_type([(k, nat_type.clone())], bool_type.clone()),
            body: curios_core::Term::func(
                [(k, nat_type)],
                curios_core::Term::nat_match(
                    curios_core::Term::free_var(&k),
                    bool_type.clone(),
                    curios_core::Term::intrinsic(curios_core::Intrinsic::Bool(true)),
                    &pred,
                    curios_core::Term::apply(
                        curios_core::Term::free_var(&walk),
                        [curios_core::Term::free_var(&pred)],
                    ),
                ),
            ),
        },
    )]);
    let subject = curios_core::Term::apply(reference("walk"), [nat_lit(200_000)]);
    let holds = definition(
        "H",
        curios_core::Term::func_type([(b, bool_type.clone())], curios_core::Term::prop()),
        curios_core::Term::func(
            [(b, bool_type)],
            curios_core::Term::bool_match(
                curios_core::Term::free_var(&b),
                curios_core::Term::prop(),
                top.clone(),
                top,
            ),
        ),
    );
    let qed = curios_core::Term::variant(
        nominal("Top"),
        Vec::<curios_core::Term>::new(),
        curios_core::Atom::from("qed"),
        Vec::<curios_core::Term>::new(),
    );

    (
        [curios_core::Item::Rec(walks), holds],
        curios_core::Term::apply(reference("H"), [subject]),
        qed,
    )
}

/// `need`, a function of one parameter at `bound` answering a natural.
fn needing(bound: &curios_core::Term) -> curios_core::Item {
    let p = fresh(Some("p"));

    definition(
        "need",
        curios_core::Term::func_type(
            [(p, bound.clone())],
            curios_core::Term::intrinsic(curios_core::Intrinsic::NatType),
        ),
        curios_core::Term::func([(p, bound.clone())], nat_lit(1)),
    )
}

/// What erasing the last of `items` charges, and what reducing `bound` alone does, in budget units. `Top` is declared beside `items`.
fn charged(items: Vec<curios_core::Item>, bound: &curios_core::Term) -> (u64, u64) {
    let unit = curios_core::test_support::declaring(
        module(items, nat_lit(0)).declarations,
        [(nominal("Top"), top_induct())],
        [],
        [],
    );
    let globals = Globals::default();
    let (rechecked, lender) = certify_declarations(
        &unit,
        DEFAULT_BUDGET,
        None,
        &globals,
        None,
        Alongside::default(),
    );
    let accepted = accepted(rechecked);

    let places = curios_core::Places::of(accepted.as_declarations());
    let noting = Noting::over(&lender);
    let erasing = Certifier::over(DEFAULT_BUDGET, &noting).read(|reader| {
        erase_through((reader, &noting), &accepted.filed(&places)).expect("the unit erases");

        // The last item is erased on a budget restored for it.
        reader.consumed().units()
    });
    let reducing = Certifier::over(DEFAULT_BUDGET, &lender).read(|reader| {
        reader.restore_budget();
        crate::reduced(reader, bound).expect("the bound reduces");
        reader.consumed().units()
    });

    (erasing, reducing)
}

/// A decided bound's stand-in is shaped without evaluating its subject: no arm of the match `H(c)` unfolds to is a function type, so it is none whatever `c` is and the stand-in is the unit constant. `head` hands `need` the proof of `H(c)`, which the certifier accepts by evaluating `c`, and erasing `head` charges under a tenth of what reducing `H(c)` alone does.
#[test]
fn a_decided_bounds_stand_in_reads_nothing_of_its_subject() {
    let ([walks, holds], bound, qed) = decided_bound();
    let head = definition(
        "head",
        curios_core::Term::intrinsic(curios_core::Intrinsic::NatType),
        curios_core::Term::apply(reference("need"), [qed]),
    );
    let (erasing, reducing) = charged(vec![walks, holds, needing(&bound), head], &bound);

    assert!(
        erasing * 10 < reducing,
        "erasing `head` charged {erasing} units, reducing its bound {reducing}"
    );
}

/// A proof's binder states nothing, and its type is not evaluated to find that out: erasing `need`, whose parameter is at `H(c)`, charges under a tenth of what reducing `H(c)` does.
#[test]
fn a_decided_proofs_binder_reads_nothing_of_its_subject() {
    let ([walks, holds], bound, qed) = decided_bound();
    let (erasing, reducing) = charged(vec![walks.clone(), holds.clone(), needing(&bound)], &bound);
    assert!(
        erasing * 10 < reducing,
        "erasing `need` charged {erasing} units, reducing its bound {reducing}"
    );

    let (erased, _) = stand_in(vec![walks, holds], bound, qed);
    assert_eq!(needed(&erased), None);
}

/// `Kind(c)`, a type a computation decides: `Kind(b)` is a match on `b`, a list's type or a number's, and `c` the subject of [`decided_bound`]. Handed back with the definitions it names.
fn decided_type() -> ([curios_core::Item; 2], curios_core::Term) {
    let ([walks, _], bound, _) = decided_bound();
    let curios_core::Subterm::Apply(apply) = &*bound else {
        unreachable!("the bound applies `H`")
    };
    let subject = apply.params().next().expect("`H` takes one").clone();

    (
        [walks, kind()],
        curios_core::Term::apply(reference("Kind"), [subject]),
    )
}

/// `Kind: (b: Bool) -> Type`, `List(Nat)` where `b` is false and `Nat` where it is true.
fn kind() -> curios_core::Item {
    let b = fresh(Some("b"));
    let bool_type = curios_core::Term::intrinsic(curios_core::Intrinsic::BoolType);
    let nat = curios_core::Term::intrinsic(curios_core::Intrinsic::NatType);
    let numbers = curios_core::Term::intrinsic(curios_core::Intrinsic::ListType(nat.clone()));

    definition(
        "Kind",
        curios_core::Term::func_type([(b, bool_type.clone())], curios_core::Term::type_ground()),
        curios_core::Term::func(
            [(b, bool_type)],
            curios_core::Term::bool_match(
                curios_core::Term::free_var(&b),
                curios_core::Term::type_ground(),
                numbers,
                nat,
            ),
        ),
    )
}

/// A value at a type a computation decides is held, handed on and answered with the computation unrun: `need` takes one, and `same` answers the one it takes. Erasing either charges under a tenth of what reducing the type does.
#[test]
fn a_decided_types_values_are_erased_with_its_subject_unrun() {
    let ([walks, kind], decided) = decided_type();
    let x = fresh(Some("x"));
    let same = definition(
        "same",
        curios_core::Term::func_type([(x, decided.clone())], decided.clone()),
        curios_core::Term::func([(x, decided.clone())], curios_core::Term::free_var(&x)),
    );

    for (name, last) in [("need", needing(&decided)), ("same", same)] {
        let (erasing, reducing) = charged(vec![walks.clone(), kind.clone(), last], &decided);
        assert!(
            erasing * 10 < reducing,
            "erasing `{name}` charged {erasing} units, reducing its type {reducing}"
        );
    }
}

/// A binder at a type of several formers states nothing, however soon running it would say which: the text decides, so what a program is emitted as follows no budget. One at a type a definition names, of one former, states what that says.
#[test]
fn a_binder_at_a_type_of_several_formers_states_nothing() {
    let nat = curios_core::Term::intrinsic(curios_core::Intrinsic::NatType);
    let soon = curios_core::Term::apply(
        reference("Kind"),
        [curios_core::Term::intrinsic(curios_core::Intrinsic::Bool(
            true,
        ))],
    );
    let (erased, _) = stand_in(vec![kind()], soon, nat_lit(3));
    assert_eq!(needed(&erased), None);

    let named = definition("Count", curios_core::Term::type_ground(), nat);
    let (erased, _) = stand_in(vec![named], reference("Count"), nat_lit(3));
    assert_eq!(needed(&erased), Some(curios_anf::BinderShape::Number));
}

/// A proof of a variable proposition states nothing: a caller may set `P` to a proposition that is a function type, whose stand-in is a function, so no register is true of every value `f` holds.
#[test]
fn a_proof_of_a_variable_proposition_states_nothing() {
    let (p, f) = (fresh(Some("P")), fresh(Some("f")));
    let nat = curios_core::Term::intrinsic(curios_core::Intrinsic::NatType);
    let binders = [
        (p, curios_core::Term::prop()),
        (f, curios_core::Term::free_var(&p)),
    ];
    let hold = definition(
        "hold",
        curios_core::Term::func_type(binders.clone(), nat.clone()),
        curios_core::Term::func(binders, nat_lit(1)),
    );

    let erased = erase(&module(vec![hold], nat_lit(0)), nat);
    assert_eq!(needed(&erased), None);
}

/// A number beside its proof is the number, so a binder that holds the two states one.
#[test]
fn a_binder_at_a_number_beside_its_proof_states_a_number() {
    let f = fresh(Some("f"));
    let nat = curios_core::Term::intrinsic(curios_core::Intrinsic::NatType);
    let top = curios_core::Term::induct_type(
        nominal("Top"),
        Vec::<curios_core::Term>::new(),
        Vec::<curios_core::Term>::new(),
    );
    let bounded =
        curios_core::Term::tuple_type([(fresh(Some("n")), nat.clone()), (fresh(Some("w")), top)]);
    let hold = definition(
        "hold",
        curios_core::Term::func_type([(f, bounded.clone())], nat.clone()),
        curios_core::Term::func([(f, bounded)], nat_lit(1)),
    );
    let mut program = module(vec![hold], nat_lit(0));
    program.declarations = curios_core::test_support::declaring(
        program.declarations,
        [(nominal("Top"), top_induct())],
        [],
        [],
    );

    assert_eq!(
        needed(&erase(&program, nat)),
        Some(curios_anf::BinderShape::Number)
    );
}

/// What the one parameter named `f` states.
fn needed(module: &curios_anf::Module) -> Option<curios_anf::BinderShape> {
    module
        .functions()
        .iter()
        .flatten()
        .flat_map(|function| &function.params)
        .filter_map(|&parameter| module.value(parameter))
        .find(|value| value.debug_name.as_deref() == Some("f"))
        .expect("a function has the parameter `f`")
        .shape
}

// induct Top : Prop | qed() end — a proposition holding nothing, which every arm of the bound above lands in.
fn top_induct() -> curios_core::InductDecl {
    curios_core::InductDecl::new(
        curios_core::UniverseContext::empty(),
        curios_core::Telescope::done(curios_core::Telescope::done(())),
        Vec::from([(
            curios_core::Atom::from("qed"),
            curios_core::test_support::case(0, curios_core::Telescope::done(Vec::new()), vec![]),
        )])
        .try_into()
        .unwrap(),
        curios_core::GroundSort::Prop(curios_core::Level::zero()),
        true,
    )
}

/// The erased program `items` and a `need` whose one parameter is at `slot` make, its entry handing `need` the proof `witness`, with what the erased call hands it there: the stand-in of a proof `slot` types. `Top` is declared beside `items`.
fn stand_in(
    items: Vec<curios_core::Item>,
    slot: curios_core::Term,
    witness: curios_core::Term,
) -> (curios_anf::Module, curios_anf::Atom) {
    let f = fresh(Some("f"));
    let nat = curios_core::Term::intrinsic(curios_core::Intrinsic::NatType);
    let mut items = items;
    items.push(definition(
        "need",
        curios_core::Term::func_type([(f, slot.clone())], nat.clone()),
        curios_core::Term::func([(f, slot)], nat_lit(1)),
    ));
    let mut program = module(
        items,
        curios_core::Term::apply(reference("need"), [witness]),
    );
    program.declarations = curios_core::test_support::declaring(
        program.declarations,
        [(nominal("Top"), top_induct())],
        [],
        [],
    );
    let erased = erase(&program, nat);
    let handed = bound(&erased)
        .find_map(|rhs| match rhs {
            curios_anf::Rhs::Apply { arguments, .. } => arguments.first().copied(),
            _ => None,
        })
        .expect("the entry calls `need`");

    (erased, handed)
}

/// `(k: Nat) => Top/qed()`, a proof of `(k: Nat) -> Top`, with the family `(k: Nat) => Top` it is a proof of at each `k`.
fn top_everywhere() -> (curios_core::Term, curios_core::Term) {
    let (k, j) = (fresh(Some("k")), fresh(Some("j")));
    let nat = curios_core::Term::intrinsic(curios_core::Intrinsic::NatType);
    let top = curios_core::Term::induct_type(
        nominal("Top"),
        Vec::<curios_core::Term>::new(),
        Vec::<curios_core::Term>::new(),
    );
    let qed = curios_core::Term::variant(
        nominal("Top"),
        Vec::<curios_core::Term>::new(),
        curios_core::Atom::from("qed"),
        Vec::<curios_core::Term>::new(),
    );

    (
        curios_core::Term::func([(k, nat.clone())], qed),
        curios_core::Term::func([(j, nat)], top),
    )
}

/// A slot whose type a definition unfolds to a function type at every argument holds a stand-in a callee can apply: `Each(P)` is `(k: Nat) -> P(k)` whatever `P` is, so the stand-in is a function of the one parameter that type has, and the proof's binder, held as that function, states no register.
#[test]
fn a_slot_typed_by_a_definition_of_a_function_type_holds_a_function_stand_in() {
    let (p, k) = (fresh(Some("P")), fresh(Some("k")));
    let nat = curios_core::Term::intrinsic(curios_core::Intrinsic::NatType);
    let family = curios_core::Term::func_type([(k, nat.clone())], curios_core::Term::prop());
    let each = definition(
        "Each",
        curios_core::Term::func_type([(p, family.clone())], curios_core::Term::prop()),
        curios_core::Term::func(
            [(p, family)],
            curios_core::Term::func_type(
                [(k, nat)],
                curios_core::Term::apply(
                    curios_core::Term::free_var(&p),
                    [curios_core::Term::free_var(&k)],
                ),
            ),
        ),
    );
    let (witness, top) = top_everywhere();
    let slot = curios_core::Term::apply(reference("Each"), [top]);

    let (erased, handed) = stand_in(vec![each], slot, witness);
    assert_eq!(arity(&erased, handed), Some(1));
    assert_eq!(needed(&erased), None);
}

/// A slot whose type a definition's match makes a function type in one arm holds a stand-in a callee can apply: `Pick(b, P)` is a match on `b` with `(k: Nat) -> P(k)` in its `true` arm, so its arms do not settle it, and `Pick(true, P)` reduced whole is that function type.
#[test]
fn a_slot_typed_by_a_match_with_a_function_arm_holds_a_function_stand_in() {
    let (b, p, k) = (fresh(Some("b")), fresh(Some("P")), fresh(Some("k")));
    let nat = curios_core::Term::intrinsic(curios_core::Intrinsic::NatType);
    let bool_type = curios_core::Term::intrinsic(curios_core::Intrinsic::BoolType);
    let family = curios_core::Term::func_type([(k, nat.clone())], curios_core::Term::prop());
    let top = curios_core::Term::induct_type(
        nominal("Top"),
        Vec::<curios_core::Term>::new(),
        Vec::<curios_core::Term>::new(),
    );
    let pick = definition(
        "Pick",
        curios_core::Term::func_type(
            [(b, bool_type.clone()), (p, family.clone())],
            curios_core::Term::prop(),
        ),
        curios_core::Term::func(
            [(b, bool_type), (p, family)],
            curios_core::Term::bool_match(
                curios_core::Term::free_var(&b),
                curios_core::Term::prop(),
                top,
                curios_core::Term::func_type(
                    [(k, nat)],
                    curios_core::Term::apply(
                        curios_core::Term::free_var(&p),
                        [curios_core::Term::free_var(&k)],
                    ),
                ),
            ),
        ),
    );
    let (witness, top) = top_everywhere();
    let slot = curios_core::Term::apply(
        reference("Pick"),
        [
            curios_core::Term::intrinsic(curios_core::Intrinsic::Bool(true)),
            top,
        ],
    );

    let (erased, handed) = stand_in(vec![pick], slot, witness);
    assert_eq!(arity(&erased, handed), Some(1));
}
