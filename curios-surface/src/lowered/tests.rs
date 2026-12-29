//! A lowered term against Core's: an embedding shares as the term does, and the walks a scope makes land over an embedded term where they land over the term.

use {
    super::*,
    crate::{Blank, MatchPattern, Slot, written_pattern},
    curios_archive::{from_bytes, to_bytes},
    curios_common::{Authored, Plicity},
    curios_core::{Apply, Argument, Atom, Build, Metavar, MetavarId, MetavarOrigin},
};

#[test]
fn an_embedding_shares_a_node_where_the_term_does() {
    let x = Term::free_var(&Free::local(0, Some("x")));
    let shared = Term::apply(x.clone(), [x]);
    let term = Term::apply(shared.clone(), [shared]);

    let lowered = embed(&term);
    let Node::Core(Subterm::Apply(Apply { head, arguments })) = &*lowered else {
        panic!("an application is embedded as one");
    };
    let [Argument { term: argument, .. }] = arguments.as_slice() else {
        panic!("its one argument is embedded with it");
    };

    assert!(Rc::ptr_eq(&head.inner, &argument.inner));
}

#[test]
fn an_embedding_is_read_back_as_the_term_it_embeds() {
    let x = Term::free_var(&Free::local(0, Some("x")));
    let term = Term::apply(x.clone(), [x]);

    let read = embed(&term)
        .core()
        .expect("no transient stands in an embedding");

    assert_eq!(read.identity(), term.identity());
}

/// Two embeddings of one graph built twice are one, and are told so in the graph's size: at two hundred levels, each naming the one before it twice, a comparison along each path would not end.
#[test]
fn two_embeddings_of_a_graph_built_twice_are_compared_in_its_size() {
    let x = Free::local(0, Some("x"));
    let built = || {
        (0..200).fold(Term::free_var(&x), |below, _| {
            Term::apply(below.clone(), [below])
        })
    };

    assert_eq!(embed(&built()), embed(&built()));
}

/// One body opened twice at one term is two graphs that keep no term of Core, and they are told one in the graph's size: at two hundred levels, each naming the one before it twice, a comparison along each path would not end.
#[test]
fn two_openings_of_one_body_are_compared_in_its_size() {
    let (x, y) = (Free::local(0, Some("x")), Free::local(1, Some("y")));
    let body = (0..200)
        .fold(Term::free_var(&x), |below, _| {
            Term::apply(below.clone(), [below])
        })
        .capture(&[&x]);
    let body = embed(&body);
    let value = Lowered::free_var(&y);
    let [this, that] = [(); 2].map(|()| body.instantiate(&[&value]));

    assert!(this.inner.core.get().is_none() && that.inner.core.get().is_none());
    assert_ne!(this.identity(), that.identity());
    // Told by no print, which would be of the tree.
    assert!(this == that);
}

#[test]
fn an_embedded_metavariable_holds_the_spine_its_term_holds() {
    let (x, y) = (Free::local(0, Some("x")), Free::local(1, Some("y")));
    let term = Term::metavar_birthed(
        MetavarId(0),
        MetavarOrigin::Hole,
        MetavarSpine::identity_over([&x, &y]),
    );

    let lowered = embed(&term);
    let Node::Core(Subterm::Metavar(Metavar { spine, .. })) = &*lowered else {
        panic!("a metavariable is embedded as one");
    };

    assert!(spine.is_identity());
}

#[test]
fn the_walks_of_a_scope_reach_a_metavariables_spine_as_cores_do() {
    let (x, y, z) = (
        Free::local(0, Some("x")),
        Free::local(1, Some("y")),
        Free::local(2, Some("z")),
    );
    let term = Term::metavar_birthed(
        MetavarId(0),
        MetavarOrigin::Hole,
        MetavarSpine::from(vec![
            Term::free_var(&x),
            Term::apply(Term::free_var(&y), [Term::free_var(&x)]),
        ]),
    );
    let captured = term.capture(&[&x]);
    let value = Term::free_var(&z);

    assert_eq!(embed(&captured), embed(&term).capture(&[&x]));
    assert_eq!(
        embed(&captured.instantiate(&[&value])),
        embed(&captured).instantiate(&[&embed(&value)]),
    );
    assert_eq!(embed(&captured.shift(2)), embed(&captured).shift(2));
    assert!(Lowered::has_loose(&embed(&captured), 0));
    assert!(!Lowered::has_loose(&embed(&captured), 1));
}

#[test]
fn capturing_instantiating_and_shifting_commute_with_an_embedding() {
    let (x, y, z) = (
        Free::local(0, Some("x")),
        Free::local(1, Some("y")),
        Free::local(2, Some("z")),
    );
    let term = Term::func(
        [(y, Term::free_var(&x))],
        Term::apply(Term::free_var(&x), [Term::free_var(&y)]),
    );
    let captured = term.capture(&[&x]);
    let value = Term::free_var(&z);

    assert_eq!(embed(&captured), embed(&term).capture(&[&x]));
    assert_eq!(
        embed(&captured.instantiate(&[&value])),
        embed(&captured).instantiate(&[&embed(&value)]),
    );
    assert_eq!(embed(&captured.shift(2)), embed(&captured).shift(2));
}

#[test]
fn a_variable_instantiated_at_a_transient_stands_as_its_node() {
    let x = Free::local(0, Some("x"));
    let captured = Term::apply(Term::free_var(&x), [Term::free_var(&x)]).capture(&[&x]);
    let hole = Lowered::lowered_hole(HoleKey(0));

    let instantiated = embed(&captured).instantiate(&[&hole]);
    let Node::Core(Subterm::Apply(Apply { head, arguments })) = &*instantiated else {
        panic!("the application stays one");
    };

    assert!(matches!(&**head, Node::Transient(Transient::Hole(_))));
    assert!(Rc::ptr_eq(&head.inner, &arguments[0].term.inner));
    assert!(Rc::ptr_eq(&head.inner, &hole.inner));
}

/// Each walk over a pattern takes its room as it goes: on a test thread none that keeps a hundred bytes a level gets through this one without.
#[test]
fn a_pattern_nested_twenty_thousand_deep_is_walked_copied_compared_and_freed() {
    const DEPTH: usize = 20_000;
    let declared = Global::Authored(Authored::from(["Deep"]));
    let leaf = |field| LoweredPattern::Struct {
        head: "Deep".to_string(),
        structure: Mention::Declaration(declared),
        fields: vec![(
            Plicity::Explicit,
            EntryLabel::Absent,
            Subpattern::from(field),
        )],
    };
    let nested = |leaf| {
        (0..DEPTH).fold(leaf, |below, level| {
            let below = Subpattern::from(below);
            match level % 4 {
                0 => LoweredPattern::Variant {
                    tag: Atom::from("some"),
                    at: WrittenAt::default(),
                    args: vec![(Plicity::Explicit, below)],
                },
                1 => LoweredPattern::Tuple(vec![(None, below)]),
                2 => LoweredPattern::List(LoweredElements::Closed(vec![below])),
                _ => LoweredPattern::Struct {
                    head: "Local".to_string(),
                    structure: Mention::Local(Free::local(0, None)),
                    fields: vec![(Plicity::Explicit, EntryLabel::Absent, below)],
                },
            }
        })
    };
    let pattern = nested(leaf(LoweredPattern::Binder));
    let hashed = |pattern: &LoweredPattern| {
        let mut hasher = DefaultHasher::new();
        pattern.hash(&mut hasher);
        hasher.finish()
    };

    assert_eq!(pattern.binders(), 1);
    let mut structures = BTreeSet::new();
    pattern.structures(&mut structures);
    assert_eq!(structures, BTreeSet::from([declared]));

    let copy = pattern.clone();
    assert!(copy == pattern);
    assert!(nested(leaf(LoweredPattern::WILDCARD)) != pattern);
    assert_eq!(hashed(&copy), hashed(&pattern));

    let written: MatchPattern = written_pattern(
        (),
        &pattern,
        &|_| false,
        &mut iter::once(Slot::Wildcard(Blank::default())),
    );
    assert!(matches!(written, MatchPattern::Struct(_)));
}

/// What rkyv derives calls itself a level at a time where it writes, checks and restores one, a pattern through a vector of its own as a term through its node: a test's thread holds neither of this depth without the room `#[archived_recursive]` stands for.
#[test]
fn a_term_and_a_pattern_nested_twenty_thousand_deep_are_written_checked_and_restored() {
    const DEPTH: usize = 20_000;
    let unit = Lowered::derive();
    let term = (0..DEPTH).fold(unit.clone(), |term, _| {
        Lowered::ascribed(term, unit.clone())
    });
    let pattern = (0..DEPTH).fold(LoweredPattern::Binder, |below, level| {
        let below = Subpattern::from(below);
        match level % 2 {
            0 => LoweredPattern::Tuple(vec![(None, below)]),
            _ => LoweredPattern::List(LoweredElements::Closed(vec![below])),
        }
    });

    let bytes = to_bytes(&term).expect("the term is written");
    assert!(from_bytes::<Lowered>(&bytes).expect("the term is checked and restored") == term);
    let bytes = to_bytes(&pattern).expect("the pattern is written");
    assert!(
        from_bytes::<LoweredPattern>(&bytes).expect("the pattern is checked and restored")
            == pattern
    );
}

/// A part embedded by the walk that embedded its whole is the part standing there, and no copy of it.
#[test]
fn a_part_embedded_after_its_whole_is_the_part_embedded_in_it() {
    let part = Term::tuple([Term::type_ground(), Term::prop()]);
    let whole = Term::tuple([part.clone(), Term::prop()]);
    let mut embedded = Embed::default();
    let held = embedded.embed(&whole);
    let again = embedded.embed(&part);

    assert_eq!(
        Lowered::tuple([held, again.clone()]).distinct_nodes(),
        1 + embed(&whole).distinct_nodes()
    );
    assert_ne!(embed(&part).identity(), again.identity());
}
