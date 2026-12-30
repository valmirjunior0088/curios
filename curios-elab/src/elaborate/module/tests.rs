//! What one run reports when an item is refused: every independent refusal in item order, nothing from an item that reaches a refused one, and a context with nothing of the refused item left in it.

use {
    super::*,
    crate::{test_support::filed, *},
    curios_common::Authored,
    curios_core::{
        Anchor, Anchored, Applications, Build, Constructors, Declarations, Definition,
        DefinitionKind, Extent, Free, Global, InductDecl, Intrinsic, Item, Nat, Nominal, Nominals,
        PartApplications, Subterm, Telescope, Term, UniverseContext, Universes,
    },
    curios_surface::{Lowered, SYNTAX, embed},
    std::{collections::BTreeSet, rc::Rc},
};

/// Elaborate a whole [`Declarations`] with no cached prefix, then zonk and check it.
fn elaborate_and_zonk_declarations(
    context: &mut Context,
    declarations: &Declarations<Lowered>,
    mounts: &[Mount],
    minted: &Rc<Minted>,
) -> Result<Declarations, Error> {
    grown(|| {
        let places = Places::of(declarations);
        let suffix = elaborate_declarations_suffix(
            context,
            nothing(),
            None,
            (declarations, mounts),
            &places,
            minted,
            None,
        )?;
        let finalized = finalize_and_check(
            context,
            suffix.declarations,
            suffix.whole,
            None,
            suffix.held,
        );
        if !suffix.refusals.is_empty() {
            return Err(refused(suffix.refusals, finalized));
        }

        Ok(finalized?.declarations)
    })
}

/// The scope of a unit elaborated from scratch, which holds nothing: one a thread, for the contexts of the whole suite.
fn nothing() -> &'static Established<'static> {
    thread_local! {
        static NOTHING: &'static Established<'static> = Box::leak(Box::new(Established::nothing()));
    }
    NOTHING.with(|nothing| *nothing)
}

fn context() -> Context<'static> {
    Context::with_default_budget(SYNTAX)
}

fn nominal(path: &str) -> Global {
    Global::Authored(Authored::from([path]))
}

fn nat() -> Term {
    Term::intrinsic(Intrinsic::NatType)
}

fn nat_lit(n: usize) -> Lowered {
    embed(&Term::intrinsic(Intrinsic::Nat(Nat::new(n))))
}

fn boolean(value: bool) -> Lowered {
    embed(&Term::intrinsic(Intrinsic::Bool(value)))
}

fn mention(path: &str) -> Lowered {
    Lowered::written(nominal(path))
}

/// `let <path> : <type_> = <body>`, as lowering hands a declaration over.
fn def_item(path: &str, type_: Term, body: Lowered) -> Item<Lowered> {
    def_named(nominal(path), type_, body)
}

/// [`def_item`] under `name`, which a path of one segment does not spell.
fn def_named(name: Global, type_: Term, body: Lowered) -> Item<Lowered> {
    Item::Def(Box::new(Definition {
        name,
        kind: DefinitionKind::Authored,
        universe_context: UniverseContext::empty(),
        proof: false,
        value_sort: None,
        type_: embed(&type_),
        body,
    }))
}

fn declarations(items: Vec<Item<Lowered>>) -> Declarations<Lowered> {
    Declarations {
        items: items.into(),
    }
}

/// Every refusal one elaboration reports: the declarations each was raised in, then what it says.
fn refusals(context: &mut Context, declarations: &Declarations<Lowered>) -> Vec<String> {
    match elaborate_and_zonk_declarations(context, declarations, &[], &Rc::default()) {
        Ok(_) => Vec::new(),
        Err(error) => error
            .each()
            .map(|error| match error {
                Error::InDeclaration { names, .. } => {
                    let names = names
                        .iter()
                        .map(|name| name.faithful().to_string())
                        .collect::<Vec<_>>();

                    format!("{}: {}", names.join(", "), error.faithful(&SYNTAX))
                }
                error => error.faithful(&SYNTAX).to_string(),
            })
            .collect(),
    }
}

#[test]
fn two_independent_refusals_are_both_reported_in_item_order() {
    let declarations = declarations(vec![
        def_item("a", nat(), boolean(true)),
        def_item("b", nat(), nat_lit(1)),
        def_item("c", nat(), boolean(false)),
    ]);

    let reports = refusals(&mut context(), &declarations);

    assert_eq!(reports.len(), 2, "{reports:?}");
    assert!(reports[0].starts_with("/a: "), "{reports:?}");
    assert!(reports[1].starts_with("/c: "), "{reports:?}");
}

/// Whether the facts of an arm rule it out is asked of a proof of `False`. Where that is not declared the question is not put, which is no budget spent, and the refusal is told as it stands.
#[test]
fn a_refusal_in_an_arm_is_told_as_it_stands_where_false_is_not_declared() {
    let mut context = context();
    let flag = context.fresh(Some("flag"));
    let truth = Term::intrinsic(Intrinsic::BoolType);
    let declarations = declarations(vec![def_item(
        "f",
        Term::func_type([(flag, truth.clone())], nat()),
        embed(&Term::func(
            [(flag, truth)],
            Term::bool_match(
                Term::free_var(&flag),
                nat(),
                Term::intrinsic(Intrinsic::Nat(Nat::new(0usize))),
                Term::intrinsic(Intrinsic::Bool(true)),
            ),
        )),
    )]);

    let reports = refusals(&mut context, &declarations);

    assert_eq!(reports.len(), 1, "{reports:?}");
    assert!(reports[0].starts_with("/f: type mismatch"), "{reports:?}");
    assert!(
        !reports[0].contains("ran out") && !reports[0].contains("never taken"),
        "{reports:?}"
    );
}

#[test]
fn a_dependent_of_a_refused_item_is_withheld_and_reports_nothing() {
    let declarations = declarations(vec![
        def_item("a", nat(), boolean(true)),
        def_item("b", nat(), mention("a")),
        def_item("c", nat(), mention("b")),
        def_item("d", nat(), nat_lit(1)),
    ]);

    let reports = refusals(&mut context(), &declarations);

    assert_eq!(reports.len(), 1, "{reports:?}");
    assert!(reports[0].starts_with("/a: "), "{reports:?}");
}

/// A name the lowering reports broken is poisoned before the first item: its own declaration and every dependent are withheld, and the survivors elaborate as if neither had been written.
#[test]
fn a_name_reported_broken_before_elaboration_withholds_its_dependents_from_the_start() {
    let mut context = context();
    context.set_broken(BTreeSet::from([nominal("a")]), BTreeSet::new());
    let declarations = declarations(vec![
        def_item("a", nat(), nat_lit(1)),
        def_item("b", nat(), mention("a")),
        def_item("c", nat(), nat_lit(2)),
    ]);

    let elaborated =
        elaborate_and_zonk_declarations(&mut context, &declarations, &[], &Rc::default())
            .expect("nothing was refused");

    assert_eq!(
        elaborated
            .items
            .iter()
            .map(Item::describe)
            .collect::<Vec<_>>(),
        ["/c"]
    );
}

/// A withheld item's registry entry leaves the module with it — an entry whose declaring item is absent would reach zonk and erasure in its lowered form.
#[test]
fn a_withheld_declaring_item_takes_its_registry_entry_out_of_the_module() {
    let mut context = context();
    context.set_broken(BTreeSet::from([nominal("T")]), BTreeSet::new());
    let entry = InductDecl::new(
        UniverseContext::empty(),
        Telescope::Done(Box::new(Telescope::Done(Box::new(())))),
        Constructors::default(),
        Lowered::type_ground(),
        true,
    );
    let declarations = declarations(vec![Item::Nominal(Nominals::new(vec![(
        nominal("T"),
        Nominal::Inductive(entry),
    )]))]);

    let elaborated =
        elaborate_and_zonk_declarations(&mut context, &declarations, &[], &Rc::default())
            .expect("nothing was refused");

    assert!(elaborated.items.is_empty());
    assert!(elaborated.induct_decls().is_empty());
    assert!(context.induct_decl(&nominal("T")).is_none());
}

/// An item elaborates after what it reads, wherever each was written, and is stored after it: the module is put in the one order its items are stored in.
#[test]
fn an_item_written_before_what_it_reads_elaborates_and_is_stored_after_it() {
    let declarations = declarations(vec![
        def_item("b", nat(), mention("a")),
        def_item("a", nat(), nat_lit(1)),
    ]);

    let elaborated =
        elaborate_and_zonk_declarations(&mut context(), &declarations, &[], &Rc::default())
            .expect("nothing was refused");

    assert_eq!(
        elaborated
            .items
            .iter()
            .map(Item::describe)
            .collect::<Vec<_>>(),
        ["/a", "/b"]
    );
}

/// The concept whose law a proof crosses a decided equality to an equation by is of the prover's vocabulary, which the walk settles before it offers the unit's lemmas: a proof asks whether the concept is in scope before it writes the crossing and waits for nothing, so a declaration elaborated ahead of the concept would be proved without it, and refused where its proof is that crossing.
#[test]
fn the_concept_a_proof_crosses_to_an_equation_by_is_settled_before_the_lemmas_are_offered() {
    let crossing = Global::Authored(SYNTAX.eql.lawful.eq.concept.authored());
    let declarations = declarations(vec![
        def_item("a", nat(), nat_lit(1)),
        def_named(crossing, nat(), nat_lit(2)),
    ]);

    let suffix = grown(|| {
        elaborate_declarations_suffix(
            &mut context(),
            nothing(),
            None,
            (&declarations, &[]),
            &Places::of(&declarations),
            &Rc::default(),
            None,
        )
    })
    .expect("the walk ends");

    assert!(suffix.refusals.is_empty(), "{:?}", suffix.refusals);
    assert_eq!(*suffix.traces.before(), BTreeSet::from([crossing]));
}

/// `False` is of the prover's vocabulary: a refused bound asks the facts in scope for it, and the library that declares it is one the walk elaborates.
#[test]
fn the_proposition_a_contradiction_is_asked_at_is_settled_before_the_lemmas_are_offered() {
    let empty = Global::Authored(SYNTAX.proof.false_type.authored());
    let declarations = declarations(vec![
        def_item("a", nat(), nat_lit(1)),
        def_named(empty, nat(), nat_lit(2)),
    ]);

    let suffix = grown(|| {
        elaborate_declarations_suffix(
            &mut context(),
            nothing(),
            None,
            (&declarations, &[]),
            &Places::of(&declarations),
            &Rc::default(),
            None,
        )
    })
    .expect("the walk ends");

    assert!(suffix.refusals.is_empty(), "{:?}", suffix.refusals);
    assert_eq!(*suffix.traces.before(), BTreeSet::from([empty]));
}

/// Two items that read each other are elaborated as one recursion, its members in the order of their names whichever is written first, and what reads either reads that item.
#[test]
fn two_items_that_read_each_other_elaborate_as_one_recursion() {
    for written in [["a", "b"], ["b", "a"]] {
        let [first, second] = written;
        let declarations = declarations(vec![
            def_item(first, nat(), mention(second)),
            def_item(second, nat(), mention(first)),
            def_item("c", nat(), mention("a")),
        ]);

        let elaborated =
            elaborate_and_zonk_declarations(&mut context(), &declarations, &[], &Rc::default())
                .expect("nothing was refused");
        let names = elaborated
            .items
            .iter()
            .map(Item::declared_names)
            .collect::<Vec<_>>();

        assert_eq!(
            names,
            [vec![nominal("a"), nominal("b")], vec![nominal("c")]]
        );
    }
}

#[test]
fn a_refused_item_leaves_no_binding_parked_work_need_or_constraint_behind() {
    let mut context = context();
    let declarations = declarations(vec![def_item("a", nat(), boolean(true))]);

    elaborate_and_zonk_declarations(&mut context, &declarations, &[], &Rc::default())
        .expect_err("refused");

    assert!(context.declared_type(&nominal("a")).is_none());
    assert_eq!(context.parked_len(), 0);
    assert!(context.take_needs().is_empty());
    assert_eq!(context.universes().constraint_count(), 0);
}

/// An attempt undone leaves no place it filed, as one another thread overtook at its very end does, whose places were filed: the attempt made after it files its own.
#[test]
fn an_attempt_undone_leaves_no_place_it_settled() {
    let mut context = context();
    let name = nominal("a");
    let declarations = declarations(vec![def_item("a", nat(), nat_lit(1))]);
    context.attempt(&[name]);
    let mark = ItemMark::begin(&context);
    context.keep_settled(vec![SettledPlace {
        at: Extent {
            anchor: Anchor::of(Anchored::Entry),
            start: 0,
            end: 1,
            stamp: 0,
        },
        type_: nat(),
        local: None,
    }]);

    mark.void(&mut context, &declarations, &[name]);

    assert!(context.take_settled().is_empty());
}

/// A proof a declaration writes is published marked, and from then on its name unfolds to nothing, in the unit that declares it and in one that mounts it: `same : (P: Prop, p: P) -> P` is a function into a proposition, and `two : Nat` beside it is published as it always was.
#[test]
fn a_published_proof_is_marked_and_unfolds_to_nothing() {
    let mut context = context();
    let proposition = Free::local(0, Some("P"));
    let proof = Free::local(1, Some("p"));
    let binders = [
        (proposition, Term::prop()),
        (proof, Term::free_var(&proposition)),
    ];
    let declarations = declarations(vec![
        def_item(
            "same",
            Term::func_type(binders.clone(), Term::free_var(&proposition)),
            embed(&Term::func(binders, Term::free_var(&proof))),
        ),
        def_item("two", nat(), nat_lit(2)),
    ]);

    let elaborated =
        elaborate_and_zonk_declarations(&mut context, &declarations, &[], &Rc::default())
            .expect("nothing was refused");

    let marked = elaborated
        .items
        .iter()
        .flat_map(Item::definitions)
        .filter(|definition| definition.proof)
        .map(|definition| definition.name)
        .collect::<Vec<_>>();
    assert_eq!(marked, [nominal("same")]);

    let (same, two) = (nominal("same"), nominal("two"));
    assert!(context.declaration_body(&same).is_none());
    assert!(context.value_at(&same, &Universes::default()).is_none());
    assert!(context.declaration_body(&two).is_some());

    let classifications = filed(&[(same, Totality::Total), (two, Totality::Total)]);
    let scope = Established::over(&[(&elaborated, &[], &classifications)]);
    let unfolds = |path| {
        scope
            .definition(&nominal(path))
            .expect("the unit declares it")
            .body
            .is_some()
    };
    assert!(!unfolds("same"));
    assert!(unfolds("two"));
}

/// A void attempt takes back the written sites it opened: the attempt made again counts its metavariables anew, so a binder read off a site the void attempt opened would be read at a type of another state, and the place would answer two openings where one stands.
#[test]
fn a_void_attempt_takes_back_the_written_sites_it_opened() {
    let mut context = context();
    let name = nominal("binds");
    let declarations = declarations(Vec::new());

    let mark = ItemMark::begin(&context);
    context.attempt(&[name]);
    context.enter_item(Some(name));
    context.open_site(Some(0), &nat(), Binding::Slot);
    mark.void(&mut context, &declarations, &[name]);

    context.attempt(&[name]);
    context.enter_item(Some(name));
    context.open_site(Some(0), &Term::type_ground(), Binding::Slot);
    let binders = context.binders_in(&[name]);

    assert_eq!(binders.len(), 1);
    assert_eq!(binders[0].1, Term::type_ground());
}

/// A void attempt and a refused one take back what they recorded of a definition: an attempt that reads applications stating nothing records none, so a summary left standing would be filed as its answer.
#[test]
fn an_undone_attempt_takes_back_what_it_recorded_of_a_definition() {
    let name = nominal("applies");
    let declarations = declarations(Vec::new());
    let recorded = |context: &mut Context| {
        let part = PartApplications::new(Vec::new(), vec![Some(Vec::new())], Vec::new());
        let mark = ItemMark::begin(context);
        context.attempt(&[name]);
        context.record_definition_totality(&name, Totality::Total);
        context.record_definition_applications(&name, Applications::new(vec![part]));
        assert!(context.filed_totality(&name).is_some());
        assert!(context.definition_applications(&name).is_some());

        mark
    };

    let mut voided = context();
    recorded(&mut voided).void(&mut voided, &declarations, &[name]);
    assert_eq!(voided.filed_totality(&name), None);
    assert!(voided.definition_applications(&name).is_none());

    let mut refused = context();
    recorded(&mut refused).undo(&mut refused, &[name]);
    assert_eq!(refused.filed_totality(&name), None);
    assert!(refused.definition_applications(&name).is_none());
}

/// What a declaration recorded is restated in one pass once it has closed over its members: a term recorded beside one that holds it is, restated, still the node the other holds, so a type recorded at each of its layers is read once and not once a layer.
#[test]
fn what_a_closing_declaration_recorded_is_restated_in_one_pass() {
    let mut context = context();
    let name = nominal("member");
    let [member, around] =
        [(0, "member"), (1, "around")].map(|(index, hint)| Free::local(index, Some(hint)));
    let instance = Universes::default();
    let declared = Term::instance(name, instance.clone());
    let inner = Term::apply(Term::free_var(&member), [nat()]);
    let outer = Term::apply(Term::free_var(&around), [inner.clone()]);
    context.record_checked(&inner, &nat());
    context.record_checked(&outer, &nat());

    Outside {
        owned: &BTreeSet::from([name]),
        instance: &instance,
        locals: &[&member],
        declared: &[&declared],
    }
    .restate_recorded(&mut context, 0, 0)
    .unwrap();

    let recorded = context.split_checked(0);
    let [(inner, ..), (outer, ..)] = recorded.as_slice() else {
        panic!("two terms were recorded");
    };
    assert_eq!(*inner, Term::apply(declared, [nat()]));
    let Subterm::Apply(outer) = &**outer else {
        panic!("an application is restated as one");
    };
    assert_eq!(outer.arguments[0].term.identity(), inner.identity());
}

/// A declaration's entry is declared into the sort its former's type ends in: handed a term that is no sort, the reading stops on the invariant, where a sort answered in its place would be one nobody wrote.
#[test]
#[should_panic(expected = "a former's type ends in the sort its declaration writes")]
fn a_former_that_ends_in_no_sort_stops_its_entry() {
    let _ = landing(&Term::intrinsic(Intrinsic::NatType));
}
