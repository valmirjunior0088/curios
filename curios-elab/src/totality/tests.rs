use {
    super::*,
    crate::{test_support::filed, *},
    curios_common::Authored,
    curios_core::{
        Build, Declarations, DefinitionKind, Intrinsic, RecItem, Trace, UniverseContext, Universes,
    },
    curios_surface::SYNTAX,
    std::rc::Rc,
};

/// A qualified top-level name, from the path a test writes. Fixture-only.
fn name(path: &str) -> Global {
    Global::Authored(Authored::from([path]))
}

/// A `def` whose body is a bare reference to `mentions`. Fixture-only: the closure reads free variables, so one reference is the whole signal.
fn mentioning(path: &str, mentions: &str) -> Item {
    Item::Def(Box::new(Definition {
        name: name(path),
        kind: DefinitionKind::Authored,
        universe_context: UniverseContext::empty(),
        proof: false,
        value_sort: None,
        type_: Term::intrinsic(Intrinsic::NatType),
        body: Term::instance(name(mentions), Universes::default()),
    }))
}

fn declarations(items: Vec<Item>) -> Declarations {
    Declarations {
        items: items.into(),
    }
}

/// The totality `context` concluded of `item`'s one definition, whose verdict waits on nothing.
fn classified(context: &Context, item: &Item) -> Totality {
    verdict(context, item).expect("the verdict waits on no goal")
}

/// The totality `context` concluded of `item`'s one definition, and `None` where its verdict waits on a goal.
fn verdict(context: &Context, item: &Item) -> Option<Totality> {
    context.classified(&item.definitions()[0].name).totality
}

#[test]
fn a_partial_name_from_another_unit_still_taints_what_mentions_it() {
    // The replay path: `caller` is user code and `prelude_partial` a partial prelude definition this unit does not contain, as a parser of `/std/Json/decode` is. The classification reads the recorded verdict, which is what keeps a user proof from mentioning a divergent prelude function, and stops at a name with none (`a_name_nothing_was_filed_of_is_never_read_as_total`).
    let mut context = Context::with_default_budget(SYNTAX);
    context.record_definition_totality(&name("prelude_partial"), Totality::Partial);
    let caller = mentioning("caller", "prelude_partial");
    classify_totality(&mut context, &caller).expect("classified");
    assert_eq!(classified(&context, &caller), Totality::Partial);

    // And the verdict is read, not assumed: the same item against a total prelude name is total.
    let mut context = Context::with_default_budget(SYNTAX);
    context.record_definition_totality(&name("prelude_partial"), Totality::Total);
    let caller = mentioning("caller", "prelude_partial");
    classify_totality(&mut context, &caller).expect("classified");
    assert_eq!(classified(&context, &caller), Totality::Total);
}

#[test]
fn partiality_crosses_a_chain_of_declarations_one_verdict_at_a_time() {
    // `first → second → outside`. Each declaration is classified as it is published, after what it reads, and a verdict is a closure: `second` records that it reaches something partial, and `first` reads that of `second` without walking into it.
    let mut context = Context::with_default_budget(SYNTAX);
    context.record_definition_totality(&name("outside"), Totality::Partial);
    let second = mentioning("second", "outside");
    let first = mentioning("first", "second");

    classify_totality(&mut context, &second).expect("classified");
    classify_totality(&mut context, &first).expect("classified");

    assert_eq!(classified(&context, &second), Totality::Partial);
    assert_eq!(classified(&context, &first), Totality::Partial);
}

/// A definition that reads one holding a goal is given no verdict, and neither is one that reads it in turn: what fills the goal may not be shown to end. Once the name has a verdict each is judged by it, and one that reaches something partial besides is partial whatever fills the goal.
#[test]
fn a_definition_that_reads_one_holding_a_goal_waits_with_it() {
    let judged = |held: Option<Totality>| {
        let mut context = Context::with_default_budget(SYNTAX);
        match held {
            Some(totality) => context.record_definition_totality(&name("held"), totality),
            None => context.record_unfilled(&name("held")),
        }
        context.record_definition_totality(&name("partial"), Totality::Partial);
        let Item::Def(definition) = mentioning("both", "held") else {
            panic!("a mention is a `let`");
        };
        let both = Item::Def(Box::new(Definition {
            type_: Term::instance(name("partial"), Universes::default()),
            ..*definition
        }));

        [
            mentioning("reader", "held"),
            mentioning("further", "reader"),
            both,
        ]
        .map(|item| {
            classify_totality(&mut context, &item).expect("classified");
            verdict(&context, &item)
        })
    };

    assert_eq!(judged(None), [None, None, Some(Totality::Partial)]);
    for (held, read) in [
        (Totality::Total, Totality::Total),
        (Totality::Unfounded, Totality::Partial),
    ] {
        assert_eq!(
            judged(Some(held)),
            [Some(read), Some(read), Some(Totality::Partial)]
        );
    }
}

/// The definitions of an item are given their verdicts at once as they are defined, so each reads its siblings' whichever is written first: `first` reaches `outside` through `second`, written after it.
#[test]
fn a_definition_written_before_the_sibling_it_reaches_a_partial_name_through_is_partial() {
    let mut context = Context::with_default_budget(SYNTAX);
    context.record_definition_totality(&name("outside"), Totality::Partial);
    let definitions = [
        mentioning("first", "second"),
        mentioning("second", "outside"),
    ]
    .iter()
    .flat_map(Item::definitions)
    .collect::<Vec<_>>();

    record_definition_totalities(&mut context, &definitions, Totality::Total).expect("recorded");

    for definition in &definitions {
        assert_eq!(
            context.filed_totality(&definition.name),
            Some(Totality::Partial)
        );
    }
}

/// A name of which nothing is filed, with no declaration waited on, is a fault of the order declarations elaborate in, and is met where it is read: taken as total, it would file a verdict nothing stands behind.
#[test]
#[should_panic(expected = "a term in hand names a declaration in hand")]
fn a_name_nothing_was_filed_of_is_never_read_as_total() {
    let mut context = Context::with_default_budget(SYNTAX);
    let caller = mentioning("caller", "elsewhere");

    let _ = classify_totality(&mut context, &caller);
}

#[test]
fn a_filed_verdict_is_what_a_later_unit_reads_back() {
    // `classify_totality` records the verdict and the unit's traces file it, and a unit in scope answers it from there: the round trip the archive relies on to hand a user program the prelude's verdicts without re-analyzing `/std`.
    let mut context = Context::with_default_budget(SYNTAX);
    context.record_definition_totality(&name("prelude_total"), Totality::Total);
    let caller = mentioning("caller", "prelude_total");
    let module = declarations(vec![caller.clone()]);
    let mut traces = Traces::default();
    let read = |traces: &Traces| {
        Established::over(&[(&module, &[], &traces.classifications(|_| true, true))])
            .definition(&name("caller"))
            .expect("the unit declares it")
            .totality
    };

    classify_totality(&mut context, &caller).expect("classified");
    let classified = vec![(name("caller"), context.classified(&name("caller")))];
    traces.share(
        name("caller"),
        Rc::new(TraceRecord::new(Traced::new(
            Trace::default(),
            Concluded {
                classified,
                ..Concluded::default()
            },
        ))),
    );
    assert_eq!(read(&traces), Totality::Total);
}

#[test]
fn an_unfounded_definition_of_another_unit_unfolds_to_nothing() {
    // A unit's filed verdicts are what a later unit reads its definitions by: one filed `Unfounded` is defined with no value to unfold to, as a proof is, which is what keeps a loop of the prelude folded in a user unit, and one filed `Partial` keeps its value.
    let looping = Free::local(0, Some("looping"));
    let Item::Def(definition) = mentioning("looping", "looping") else {
        panic!("a mention is a `let`");
    };
    let recursion = RecItem::try_new(vec![(
        looping,
        Definition {
            body: Term::free_var(&looping),
            ..*definition
        },
    )])
    .expect("one member states one scheme");
    let module = declarations(vec![
        Item::Rec(recursion),
        mentioning("reaching", "elsewhere"),
    ]);
    let classifications = filed(&[
        (name("looping"), Totality::Unfounded),
        (name("reaching"), Totality::Partial),
    ]);
    let established = Established::over(&[(&module, &[], &classifications)]);
    let body = |path: &str| {
        established
            .definition(&name(path))
            .expect("the unit declares it")
            .body
    };

    assert!(body("looping").is_none());
    assert!(body("reaching").is_some());
}
