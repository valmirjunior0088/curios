use {
    super::*,
    crate::{test_support::*, *},
    curios_common::{Authored, Qualifier, RootKind},
};

fn definition(name: &str, universe_context: UniverseContext) -> Definition {
    let global = Global::Authored(Authored::from([name]));
    Definition {
        name: global,
        kind: DefinitionKind::Authored,
        universe_context,
        proof: false,
        value_sort: None,
        type_: Term::type_ground(),
        body: Term::instance(global, Universes::default()),
    }
}

/// `name`, a member of a group that names it by `member`, whose body is that one name.
fn member(name: &str, universe_context: UniverseContext, member: &Free) -> Definition {
    Definition {
        body: Term::free_var(member),
        ..definition(name, universe_context)
    }
}

/// A top-level group binds its members in its own scopes: a member's body names the local the group closed over, which the group's binder takes, and the group publishes the member under its declaration.
#[test]
fn a_top_level_rec_item_binds_its_members_in_the_shared_group() {
    let loop_ = fresh(Some("loop"));
    let rec = RecItem::new(vec![(
        loop_,
        member("loop", UniverseContext::empty(), &loop_),
    )]);

    assert!(
        rec.group
            .iter()
            .next()
            .unwrap()
            .body
            .body()
            .mentions()
            .is_empty()
    );
    let opened = rec.definitions();
    assert_eq!(
        opened[0].body,
        Term::instance(
            Global::Authored(Authored::from(["loop"])),
            Universes::default()
        )
    );
}

/// What a member states as its inhabitant is a term the item states: what it names is reached, and each question asked of an item's terms is asked of it, the levels it mentions by the scheme's and what it holds by every position's.
#[test]
fn an_inhabitant_is_asked_what_its_members_type_and_body_are() {
    let loop_ = fresh(Some("loop"));
    let base = Term::instance(
        Global::Authored(Authored::from(["base"])),
        Universes::default(),
    );
    let without = RecItem::new(vec![(
        loop_,
        member("loop", UniverseContext::empty(), &loop_),
    )]);
    let stating = without.with_inhabitants(&[loop_], vec![Some(base.clone())]);

    for (rec, stated) in [(without, false), (stating, true)] {
        let item = Item::Rec(rec);
        let mut held = Vec::new();
        item.each_term(|term| held.push(term.clone()));

        assert_eq!(held.contains(&base), stated);
        assert_eq!(item.schemes()[0].2.contains(&base), stated);
        assert_eq!(
            item.reaches()
                .contains(&Global::Authored(Authored::from(["base"]))),
            stated
        );
    }
}

#[test]
fn recursive_members_cannot_silently_discard_different_universe_contexts() {
    let polymorphic = UniverseContext {
        parameter_count: 1,
        quality_count: 0,
        constraints: Vec::new(),
    };
    let (left, right) = (fresh(Some("left")), fresh(Some("right")));

    assert_eq!(
        RecItem::try_new(vec![
            (left, member("left", UniverseContext::empty(), &left)),
            (right, member("right", polymorphic, &right)),
        ])
        .unwrap_err(),
        UniverseError::MismatchedRecursiveContexts,
    );
}

/// A module carrying `body` in its one definition.
fn stored(body: Term) -> Declarations {
    Declarations {
        items: vec![Item::Def(Box::new(Definition {
            name: Global::Authored(Authored::from(["held"])),
            kind: DefinitionKind::Authored,
            universe_context: UniverseContext::empty(),
            proof: false,
            value_sort: None,
            type_: Term::intrinsic(crate::Intrinsic::NatType),
            body,
        }))]
        .into(),
    }
}

/// `declarations` declaring `witness`, a definition introduced as a witness.
fn declaring_witness(mut declarations: Declarations, witness: Global) -> Declarations {
    declarations.items.push(Item::Def(Box::new(Definition {
        name: witness,
        kind: DefinitionKind::Witness,
        ..definition("witness", UniverseContext::empty())
    })));

    declarations
}

/// The mounts of a unit that claims `/mine`.
fn mine() -> Vec<Mount> {
    vec![Mount::new(Qualifier::from(["mine"]), RootKind::Ordinary)]
}

/// Each of the three things no finished module holds is found, with the name owning its position, and nothing of an item that is not handed in, which a walk over a baseline leaves out.
///
/// A metavariable is found beneath a term as at its head, and beside a local of its position.
#[test]
fn what_no_finished_module_holds_is_found_where_it_stands() {
    let owner = Some(Global::Authored(Authored::from(["held"])));
    let local = Free::local(7, Some("y"));
    let hole = MetavarId::from(3);

    for (body, held) in [
        (Term::free_var(&local), vec![Unfinished::FreeLocal(local)]),
        (Term::hole(hole), vec![Unfinished::Metavar(hole)]),
        (
            Term::var(Var::bound(2)),
            vec![Unfinished::LooseIndex { reach: 3 }],
        ),
        (
            Term::apply(Term::free_var(&local), [Term::hole(hole)]),
            vec![Unfinished::Metavar(hole), Unfinished::FreeLocal(local)],
        ),
    ] {
        let declarations = stored(body);

        assert_eq!(
            unfinished_of(declarations.items.iter()),
            held.into_iter().map(|held| (owner, held)).collect(),
        );
    }
    assert_eq!(unfinished_of([]), BTreeSet::new());
}

/// The control. A scope's body legitimately carries the indices its own binders bind, and a free *global* is how one definition names another: every term of every module holds some of either.
#[test]
fn a_finished_term_names_its_own_binders_and_other_definitions() {
    let binder = Free::local(11, Some("x"));
    for body in [
        Term::func(
            [(binder, Term::intrinsic(crate::Intrinsic::NatType))],
            Term::free_var(&binder),
        ),
        Term::instance(
            Global::Authored(Authored::from(["elsewhere"])),
            Universes::default(),
        ),
    ] {
        assert_eq!(unfinished_of(stored(body).items.iter()), BTreeSet::new());
    }
}

/// A witness declared here, scoped to a mount this module does not own.
///
/// A witness's name holds the module that declares it, so a module declaring a witness under somebody else's mount is claiming a name in a space it does not own, which two units could both declare.
#[test]
fn a_stored_unit_may_not_declare_a_witness_under_a_mount_it_does_not_own() {
    let witness = Global::Witness(WitnessId::Unspelled {
        module: Qualifier::from(["theirs", "Shape"]),
        place: 0,
    });
    let declarations =
        declaring_witness(stored(Term::intrinsic(crate::Intrinsic::NatType)), witness);

    assert_eq!(
        validate_stored_identities(&declarations, &mine()),
        Err(Positional::UnscopedWitness { witness })
    );
}

/// A witness declared here under its place among its module's witnesses: the name a signature that spells no key is lowered under, which the same text written in another order gives to another declaration.
#[test]
fn a_stored_unit_may_not_declare_a_witness_under_its_place() {
    let witness = Global::Witness(WitnessId::Unspelled {
        module: Qualifier::from(["mine", "Shape"]),
        place: 0,
    });
    let declarations =
        declaring_witness(stored(Term::intrinsic(crate::Intrinsic::NatType)), witness);

    assert_eq!(
        validate_stored_identities(&declarations, &mine()),
        Err(Positional::PlacedWitness { witness })
    );

    let spelled = Global::Witness(WitnessId::Spelled {
        concept: Authored::from(["mine", "Show"]),
        key: WitnessKey::from([HeadKey::Nat]),
        module: Qualifier::from(["mine", "Shape"]),
        place: 0,
    });
    let declarations =
        declaring_witness(stored(Term::intrinsic(crate::Intrinsic::NatType)), spelled);

    assert_eq!(validate_stored_identities(&declarations, &mine()), Ok(()));
}

/// The control that keeps the refusal about *declaring*, not about mentioning.
///
/// A stored unit legitimately names witnesses its predecessors declared, scoped to their mounts — every unit compiled against `/std` does. Reading this question off the terms instead of off the declarations would refuse all of them, which is why it is asked over [`Declarations::witnesses`], the names the module declares as witnesses, and deliberately not through the position walk.
#[test]
fn a_stored_unit_may_name_a_witness_another_mount_declared() {
    let declarations = stored(Term::instance(
        Global::Witness(WitnessId::Unspelled {
            module: Qualifier::from(["theirs", "Shape"]),
            place: 3,
        }),
        Universes::default(),
    ));

    assert_eq!(validate_stored_identities(&declarations, &mine()), Ok(()));
}

/// A module with no registry and no entry, over `items`.
fn over(items: Vec<Item>) -> Declarations {
    Declarations {
        items: items.into(),
    }
}

fn authored(name: &str) -> Global {
    Global::Authored(Authored::from([name]))
}

/// A construction names its declaration in the registry rather than in the variable graph, so `mentions` misses the edge and `reaches` must not.
#[test]
fn a_construction_reaches_the_nominal_head_it_never_mentions() {
    let mut packed = definition("packed", UniverseContext::empty());
    packed.body = Term::struct_(
        authored("Box"),
        Vec::<Term>::new(),
        [Term::intrinsic(crate::Intrinsic::NatType)],
    );

    assert!(!packed.mentions().contains(&authored("Box")));
    assert!(packed.reaches().contains(&authored("Box")));
}

/// A field read names its structure in the field and a match its family in its cases, and each may be the one node that does: a method called on a known witness names its concept so.
#[test]
fn a_field_read_and_a_match_reach_what_they_take_apart() {
    let packed = || Term::instance(authored("packed"), Universes::default());

    for body in [
        Term::proj_struct(packed(), authored("Box"), 0),
        Term::induct_match(
            authored("Box"),
            packed(),
            nat_type(),
            [("some", Vec::new(), nat(5)), ("none", Vec::new(), nat(6))],
        ),
    ] {
        let mut read = definition("read", UniverseContext::empty());
        read.body = body;

        assert!(
            !read.mentions().contains(&authored("Box")),
            "{:?}",
            read.body
        );
        assert!(read.reaches().contains(&authored("Box")), "{:?}", read.body);
    }
}

/// A record whose one field is a `Payload`, under `universe_context`.
fn record(universe_context: UniverseContext) -> Nominal {
    Nominal::Struct(StructDecl {
        universe_context,
        arity: Telescope::done(Telescope::build(
            [(
                Free::local(0, Some("value")),
                Term::instance(authored("Payload"), Universes::default()),
            )],
            (),
        )),
        result_sort: GroundSort::Type(Level::zero()),
        rep_public: true,
        polarities: Vec::new(),
        variances: Vec::new(),
    })
}

/// The item declaring `name` a record whose one field is a `Payload`.
fn boxed(name: &str) -> Item {
    Item::Nominal(Nominals::new(vec![(
        authored(name),
        record(UniverseContext::empty()),
    )]))
}

/// `First` and `Second`, two records of one declaration under the empty scheme.
fn two_records() -> Nominals {
    Nominals::new(vec![
        (authored("First"), record(UniverseContext::empty())),
        (authored("Second"), record(UniverseContext::empty())),
    ])
}

/// A scheme of one level parameter: another than the empty one.
fn one_level() -> UniverseContext {
    UniverseContext {
        parameter_count: 1,
        ..UniverseContext::empty()
    }
}

// A declaration's entries are of one kind whichever door built it: `Second` replaced by a family beside the record `First` is refused in the words `Nominals::new` refuses a mixed list in.
#[test]
#[should_panic(expected = "a declaration's entries are of one kind")]
fn an_entry_replaced_by_one_of_another_kind_is_refused() {
    let (_, family) = bits();

    two_records().with_entries(|name, _| {
        (*name == authored("Second")).then(|| Nominal::Inductive(family.clone()))
    });
}

// And under one scheme: `Second` replaced by a record of one level parameter beside `First` under none is refused, where every entry replaced so is the declaration under that scheme.
#[test]
#[should_panic(expected = "a declaration's entries share one scheme")]
fn an_entry_replaced_by_one_under_another_scheme_is_refused() {
    let replaced = two_records().with_entries(|_, _| Some(record(one_level())));
    assert_eq!(replaced.universe_context(), &one_level());

    two_records()
        .with_entries(|name, _| (*name == authored("Second")).then(|| record(one_level())));
}

/// A struct's field types live only in its registry entry, so the item declaring it reaches them through the entry.
#[test]
fn a_struct_declaration_reaches_its_field_types() {
    let declarations = over(vec![boxed("Box")]);

    let reached = declarations.items[0].reaches();

    assert!(reached.contains(&authored("Payload")));
}

/// A unit's nominal marks are read off the formers its entries make, which each place says of its names: of a stored module the entries are restored, and no other item is, each other item standing on bytes that hold none.
#[test]
fn nominal_marks_read_the_type_formers_and_no_other_item() {
    let former = boxed("Box");
    let items = [
        Item::Def(Box::new(definition("before", UniverseContext::empty()))),
        former.clone(),
        Item::Def(Box::new(definition("after", UniverseContext::empty()))),
    ];
    let unreadable = || Blob::of(b"no item".to_vec());
    let parts = vec![
        unreadable(),
        Blob::of(
            curios_archive::to_bytes(&former)
                .expect("an item archives")
                .to_vec(),
        ),
        unreadable(),
    ];

    let mut declarations = over(Vec::new());
    declarations.items = Items::parted(Outlines::of(&Items::from(items.to_vec())), parts)
        .expect("a part for each item");

    let marks = declarations.nominal_plicities(&declarations.located());

    assert!(
        marks.is_empty(),
        "a nullary former has no parameter to mark"
    );
}

/// `name`, whose body mentions each of `mentioned`.
fn reading(name: &str, mentioned: &[&str]) -> Item {
    let mut reading = definition(name, UniverseContext::empty());
    reading.body = Term::tuple(
        mentioned
            .iter()
            .map(|mentioned| Term::instance(authored(mentioned), Universes::default())),
    );

    Item::Def(Box::new(reading))
}

/// What an item reaches is remembered beside it and never past it: an item put where another stood answers for itself, in a version of a unit made whole and in one of a unit stored, and the items the version was made from answer as they did.
#[test]
fn an_item_put_where_another_stood_answers_for_what_it_reaches_itself() {
    let items = [reading("kept", &["one"]), reading("moved", &["one"])];
    let made = Items::from(items.to_vec());
    let parts = items
        .iter()
        .map(|item| {
            Blob::of(
                curios_archive::to_bytes(item)
                    .expect("an item archives")
                    .to_vec(),
            )
        })
        .collect();
    let stored = Items::parted(Outlines::of(&made), parts).expect("a part for each item");
    let reached = |items: &Items| {
        items
            .places()
            .map(|place| items.reached(place).to_vec())
            .collect::<Vec<_>>()
    };
    let (one, two) = (vec![authored("one")], vec![authored("two")]);

    for earlier in [made.version(), stored.version()] {
        assert_eq!(reached(&earlier), [one.clone(), one.clone()]);

        let mut edited = earlier.clone();
        let moved = edited.places().nth(1).expect("the second of two");
        edited.replace(moved, reading("moved", &["two"]));

        assert_eq!(reached(&edited), [one.clone(), two.clone()]);
        assert_eq!(reached(&earlier), [one.clone(), one.clone()]);
    }
}

/// The first name of each item, in the order the module holds them.
fn names(declarations: &Declarations) -> Vec<String> {
    declarations.items.iter().map(Item::describe).collect()
}

/// An item follows what the registry entries it declares reach, which no term of its own names.
#[test]
fn an_item_follows_what_its_registry_entry_reaches() {
    let declarations = over(vec![boxed("Box"), reading("Payload", &[])]);

    assert_eq!(names(&declarations.ordered()), ["/Payload", "/Box"]);
}

/// A lexicon revised at the names a module changed answers as the module's own does: a name added shortens against the others and a name taken away no longer counts, a former made again as a plain definition writes no fields, and a former new to the module writes its own.
#[test]
fn a_lexicon_revised_at_what_changed_answers_as_the_whole_one() {
    let nested = |path: &[&str]| {
        let mut definition = definition("placeholder", UniverseContext::empty());
        definition.name = Global::Authored(
            Authored::read(Qualifier::from(path.to_vec())).expect("a declaration's path"),
        );
        Item::Def(Box::new(definition))
    };
    let then = over(vec![
        boxed("Box"),
        reading("Payload", &[]),
        nested(&["a", "shared"]),
        nested(&["gone", "shared"]),
    ]);
    let now = over(vec![
        Item::Def(Box::new(definition("Box", UniverseContext::empty()))),
        boxed("Crate"),
        reading("Payload", &[]),
        nested(&["a", "shared"]),
        nested(&["b", "other"]),
    ]);
    let changed = [
        authored("Box"),
        authored("Crate"),
        Global::Authored(Authored::from(["gone", "shared"])),
        Global::Authored(Authored::from(["b", "other"])),
    ]
    .into_iter()
    .collect::<BTreeSet<_>>();

    let revised = now.lexicon_over(&then.lexicon(), &Places::of(&now), &changed);
    let read = |lexicon: &Lexicon| {
        then.symbols()
            .into_iter()
            .chain(now.symbols())
            .map(|name| {
                let carried = suffixes_of(&name)
                    .iter()
                    .map(|suffix| lexicon.symbols.carrying(suffix))
                    .collect::<Vec<_>>();
                let fields = lexicon
                    .members
                    .fields
                    .get(&name)
                    .map(|fields| fields.to_vec());

                (lexicon.symbols.contains(&name), carried, fields)
            })
            .collect::<Vec<_>>()
    };
    assert_eq!(read(&revised), read(&now.lexicon()));
    assert_eq!(
        then.lexicon().symbols.carrying("shared"),
        2,
        "two names end in `shared`"
    );
    assert_eq!(
        revised.symbols.carrying("shared"),
        1,
        "the one ending in `shared` with it is gone"
    );
}

/// `Bits` in the root: a case for each of `zero`, `one` and `two`, holding that many naturals, so no two cases spell alike.
fn bits() -> (Item, InductDecl) {
    let case = |tag: &str, held: u64| {
        let payload = (0..held)
            .map(|index| {
                (
                    Free::local(index, Some("held")),
                    Term::intrinsic(crate::Intrinsic::NatType),
                )
            })
            .collect::<Vec<_>>();

        (
            Atom::from(tag),
            InductParam::over::<Free>(&[], Telescope::build(payload, Vec::new())),
        )
    };
    let declaration = InductDecl::new(
        UniverseContext::empty(),
        Telescope::build(
            Vec::<(Free, Term)>::new(),
            Telescope::build(Vec::<(Free, Term)>::new(), ()),
        ),
        Constructors::try_from(vec![case("zero", 0), case("one", 1), case("two", 2)]).unwrap(),
        GroundSort::Type(Level::zero()),
        false,
    );
    let item = Item::Nominal(Nominals::new(vec![(
        authored("Bits"),
        Nominal::Inductive(declaration.clone()),
    )]));

    (item, declaration)
}

/// An item makes one constructor of a family it declares as the family's entry makes each of its cases, and none for a name no case holds: a reader of one constructor is handed what `Made::constructors` makes of that case, made alone.
#[test]
fn an_item_makes_one_constructor_as_its_family_makes_each() {
    let (item, declaration) = bits();
    let every = Made::constructors(Authored::from(["Bits"]), &declaration);

    assert_eq!(every.len(), 3);
    for made in &every {
        assert_eq!(item.constructor(&made.name).as_ref(), Some(made));
    }
    assert_eq!(
        item.constructor(&Global::Authored(Authored::from(["Bits", "three"]))),
        None
    );
}
