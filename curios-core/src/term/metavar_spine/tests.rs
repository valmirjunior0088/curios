//! A spine's facts are its entries', however it was built, and only a spine built as the identity is known for one.

use {super::*, crate::*, curios_common::Qualifier, std::hash::DefaultHasher};

fn local(id: u64, name: &str) -> Free {
    Free::local(id, Some(name))
}

fn hash_of(spine: &MetavarSpine) -> u64 {
    let mut hasher = DefaultHasher::new();
    spine.hash(&mut hasher);
    hasher.finish()
}

#[test]
fn a_spine_holds_the_facts_of_its_entries() {
    let entries = vec![
        Term::free_var(&local(4, "a")),
        Term::var(Var::bound(2)),
        Term::free_var(&local(1, "b")),
        Term::intrinsic(Intrinsic::Nat(Nat::new(3usize))),
    ];
    let spine = MetavarSpine::from(entries.clone());

    assert_eq!(spine.reach(), 3);
    assert_eq!(spine.newest_local(), Some(4));
    assert!(!spine.has_transient());
    assert!(!spine.has_group());
    assert!(!spine.has_universe_meta());

    // Rewriting the one entry that reached past the spine and the newest local leaves the older local the newest.
    let rewritten = spine
        .rewritten(
            |_, _| false,
            |entry| {
                (entry.newest_local() == Some(4) || entry.reach() > 0).then(|| {
                    Term::instance(
                        Global::Authored(Qualifier::from(["g"])),
                        Universes::default(),
                    )
                })
            },
        )
        .expect("two entries were rewritten");
    assert_eq!(rewritten.reach(), 0);
    assert_eq!(rewritten.newest_local(), Some(1));
    assert_eq!(rewritten.len(), 4);
}

#[test]
fn two_spines_of_one_list_of_entries_are_one_spine() {
    let names = [local(0, "a"), local(1, "b"), local(2, "c")];
    let identity = MetavarSpine::identity_over(&names);
    let listed = MetavarSpine::from(names.iter().map(Term::free_var).collect::<Vec<_>>());

    assert_eq!(identity, listed);
    assert_eq!(hash_of(&identity), hash_of(&listed));
    assert!(identity.is_identity());
    assert!(!listed.is_identity());

    let reordered = MetavarSpine::from(
        [&names[1], &names[0], &names[2]]
            .into_iter()
            .map(Term::free_var)
            .collect::<Vec<_>>(),
    );
    assert_ne!(identity, reordered);
}

#[test]
fn only_a_walk_that_rewrites_an_entry_loses_the_identity() {
    let names = [local(0, "a"), local(1, "b")];
    let identity = MetavarSpine::identity_over(&names);

    assert!(identity.rewritten(|_, _| false, |_| None).is_none());
    let rewritten = identity
        .rewritten(
            |_, _| false,
            |entry| (*entry == Term::free_var(&names[1])).then(|| Term::var(Var::bound(0))),
        )
        .expect("one entry was rewritten");
    assert!(!rewritten.is_identity());
    assert_eq!(identity.len(), 2);
    assert!(identity.is_identity());
    assert!(MetavarSpine::from(Vec::<Term>::new()).is_identity());
}

/// A spine's names are its entries', each counted by the entries holding it: rewriting one entry that held a name leaves it where another entry still does, and takes it out where none does.
#[test]
fn a_spine_holds_the_names_of_its_entries() {
    let (a, b) = (local(1, "a"), local(2, "b"));
    let g = Global::Authored(Qualifier::from(["g"]));
    let spine = MetavarSpine::from(vec![
        Term::free_var(&a),
        Term::apply(
            Term::instance(g, Universes::default()),
            [Term::free_var(&a)],
        ),
        Term::free_var(&b),
    ]);
    let names = |spine: &MetavarSpine| spine.mentions().iter().copied().collect::<Vec<_>>();
    let (g, held_a, held_b) = (
        Mention::Declaration(g),
        Mention::Local(a),
        Mention::Local(b),
    );
    assert_eq!(names(&spine), [g, held_a, held_b]);

    let rewritten = spine
        .rewritten(
            |_, _| false,
            |entry| (*entry == Term::free_var(&a)).then(|| Term::var(Var::bound(0))),
        )
        .expect("an entry was rewritten");
    assert_eq!(names(&rewritten), [g, held_a, held_b]);

    let rewritten = rewritten
        .rewritten(
            |_, _| false,
            |entry| (*entry == Term::free_var(&b)).then(|| Term::var(Var::bound(1))),
        )
        .expect("an entry was rewritten");
    assert_eq!(names(&rewritten), [g, held_a]);
    assert!(rewritten.mentions_any(&Names::new([a, b])));
    assert!(!rewritten.mentions_any(&Names::new([b])));
}

/// A metavariable's free variables are its spine's names, the one set the spine keeps, read without reading an entry.
#[test]
fn a_metavariables_set_is_its_spines() {
    let spine = MetavarSpine::identity_over(&[local(0, "a"), local(1, "b"), local(2, "c")]);
    let hole = Term::metavar_birthed(MetavarId(5), MetavarOrigin::Hole, spine.clone());

    assert!(hole.mentions().shares(&spine.mentions()));
    assert!(
        Term::tuple([hole.clone(), Term::free_var(&local(1, "b"))])
            .mentions()
            .shares(&spine.mentions())
    );
}

/// A capture of the newest binder reads the entry holding it and passes over every run of older ones, so a spine as wide as a long scope costs the capture a path through it rather than its width.
#[test]
fn a_rewrite_passes_over_the_runs_it_cannot_change() {
    let names = (0..10_000)
        .map(|index| local(index, "x"))
        .collect::<Vec<_>>();
    let spine = MetavarSpine::identity_over(&names);
    let newest = Term::free_var(&names[9_999]);

    let mut visited = 0;
    let captured = spine
        .rewritten(
            |reach, newest_local| reach == 0 && newest_local.is_none_or(|index| index < 9_999),
            |entry| {
                visited += 1;
                (*entry == newest).then(|| Term::var(Var::bound(0)))
            },
        )
        .expect("the newest entry is captured");

    assert_eq!(visited, 1);
    assert_eq!(captured.reach(), 1);
    assert_eq!(captured.newest_local(), Some(9_998));
    assert_eq!(captured.mentions().len(), 9_999);
}

/// The metavariables born under one scope share its spine, and a capture over that scope's binders rewrites it once for all of them: a codomain holding an operator a parameter would otherwise rewrite the whole scope at each of the operator's metavariables.
#[test]
fn a_capture_rewrites_a_shared_spine_once() {
    let names = (0..64).map(|index| local(index, "x")).collect::<Vec<_>>();
    let spine = MetavarSpine::identity_over(&names);
    let holes = (0..3)
        .map(|id| Term::metavar_birthed(MetavarId(id), MetavarOrigin::Hole, spine.clone()))
        .collect::<Vec<_>>();
    let binders = names.iter().collect::<Vec<_>>();

    let captured = Term::tuple(holes).capture(&binders);

    let Subterm::Tuple(tuple) = &*captured else {
        panic!("a tuple captures to a tuple");
    };
    let spines = tuple
        .fields
        .iter()
        .map(|field| match &**field {
            Subterm::Metavar(metavar) => metavar.spine.clone(),
            _ => panic!("a hole captures to a hole"),
        })
        .collect::<Vec<_>>();
    assert_eq!(spines[0].reach(), 64);
    assert!(
        spines
            .iter()
            .all(|captured| captured.same_version(&spines[0]))
    );
}
