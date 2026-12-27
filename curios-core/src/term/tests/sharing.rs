//! Memoized rewrites keep sharing, and a deep term compares, releases and captures without native recursion.

use {
    crate::{spine::test_support::unpaid, term::test_support::*, *},
    curios_archive::{Pooled, access, from_bytes, to_bytes},
    curios_num::{Binary, Natural},
    std::{
        collections::{BTreeSet, hash_map::DefaultHasher},
        hash::{Hash, Hasher},
        rc::Rc,
    },
};

#[test]
fn a_memoized_rewrite_keeps_a_shared_subterm_shared() {
    let f = Free::local(0, Some("f"));
    let x = Free::local(1, Some("x"));
    let shared = Term::apply(Term::free_var(&f), [Term::free_var(&x)]);
    let term = Term::tuple([shared.clone(), shared]);

    let rewritten: Term = term.traverse(&mut Visit::rewriting_shared(Box::new(|_, _| None)));

    let Subterm::Tuple(tuple) = rewritten.as_ref() else {
        panic!("the rewrite changed the term's shape");
    };
    assert!(
        Rc::ptr_eq(&tuple.fields[0].inner, &tuple.fields[1].inner),
        "a memoized rewrite split one shared subterm into two nodes"
    );
}

/// A memoized walk answers a shared node once, and each occurrence under its own extent: one node under two extents comes back under the same two, through a capture and through a hook that extents its answer by the occurrence it replaced, while a hook's own replacement keeps the extent it was given. Handed back as stored, a hit would give the second occurrence the first one's extent, so a diagnostic there would point at the other.
#[test]
fn a_memoized_walk_keeps_each_occurrence_s_extent() {
    let extent = |start| Some(written_at(start));
    let f = Free::local(0, Some("f"));
    let x = Free::local(1, Some("x"));
    let shared = Term::apply(Term::free_var(&f), [Term::free_var(&x)]);
    let term = Term::tuple([
        shared.clone().occurring_at(extent(0)),
        shared.clone().occurring_at(extent(2)),
    ]);
    let extents = |walked: &Term| {
        let Subterm::Tuple(tuple) = walked.as_ref() else {
            panic!("the walk changed the term's shape");
        };
        (tuple.fields[0].extent(), tuple.fields[1].extent())
    };

    assert_eq!(extents(&term.capture(&[&x])), (extent(0), extent(2)));

    let needle = shared.clone();
    let spanned_by_occurrence: Term = term.traverse(&mut Visit::rewriting_shared(Box::new(
        move |_, node: &Term| {
            (*node == needle).then(|| Term::free_var(&f).occurring_at(node.extent()))
        },
    )));
    assert_eq!(extents(&spanned_by_occurrence), (extent(0), extent(2)));

    let replacement = Term::free_var(&x).occurring_at(extent(4));
    let spanned_by_hook: Term = term.traverse(&mut Visit::rewriting_shared(Box::new(
        move |_, node: &Term| (*node == shared).then(|| replacement.clone()),
    )));
    assert_eq!(extents(&spanned_by_hook), (extent(4), extent(4)));
}

/// A rewrite that rebuilds a shared node once per *occurrence* rather than once per node turns a DAG into its expansion. This is the shape where it matters: a chain threading a state, where every link mentions the previous state, is linear in distinct nodes but triangular expanded. Losing the memo here costs O(n²) nodes for n links, and every later pass over the term inherits it.
#[test]
fn a_memoized_rewrite_keeps_a_shared_chain_linear() {
    let lead = Free::local(0, Some("lead"));
    let stop = Free::local(1, Some("stop"));
    let step = Free::local(2, Some("step"));
    let depth = 200;
    let mut state = Term::free_var(&lead);
    let mut chain = Term::free_var(&stop);
    for _ in 0..depth {
        chain = Term::tuple([state.clone(), chain]);
        state = Term::apply(Term::free_var(&step), [state]);
    }

    assert!(
        distinct_nodes(&chain) < 4 * depth,
        "the fixture itself is not shared, so the test proves nothing"
    );

    let rewritten: Term = chain.traverse(&mut Visit::rewriting_shared(Box::new(|_, _| None)));

    assert_eq!(
        distinct_nodes(&rewritten),
        distinct_nodes(&chain),
        "a memoized rewrite expanded the shared chain"
    );
}

#[test]
fn deep_terms_compare_without_native_recursion() {
    // Equality recursing once per link would answer a term this tall by aborting the process. Two independently built spines are structurally equal but share no node, which is exactly the case that has to walk.
    assert_eq!(deep_spine(0), deep_spine(0));
    assert_ne!(deep_spine(0), deep_spine(1));
}

#[test]
fn deep_terms_are_released_without_native_recursion() {
    // The other half: releasing a spine this tall would recurse once per link through the derived drop of the `Rc` chain. Every term built here goes out of scope at the end of the test, which is the whole point.
    let shared = deep_spine(0);
    let sharing = Term::tuple([shared.clone(), shared.clone()]);

    assert_eq!(sharing, Term::tuple([shared.clone(), shared]));
}

#[test]
fn deep_terms_are_captured_without_native_recursion() {
    // `capture` is no rewriting mode, and the iterative spine path is gated on those, so every link here is one native descent — the case the two fixtures above never reach, since equality walks a worklist and the drop is iterative. A capture of a whole normal form that begins inside the `grown` segment with no check per level would run it to the guard page and die as a bare `SIGBUS`; the traversal re-enters `recurse` at every level, so it maps another segment instead.
    let name = Free::local(0, None);
    let argument = Term::free_var(&name);
    let mut term = Term::free_var(&name);
    for _ in 0..TALL {
        term = Term::apply(term, [argument.clone()]);
    }

    let captured = term.capture(&[&name]);

    assert!(
        !captured.mentions().contains(name),
        "every occurrence was bound"
    );
}

/// What rkyv derives calls itself a level of the term at each of the four, on whatever thread it is asked from: a test's holds none of this height without the room `#[archived_recursive]` stands for.
#[test]
fn a_tall_term_is_written_checked_and_restored_on_a_small_stack() {
    let argument = Term::free_var(&Free::local(0, None));
    let term = (0..TALL).fold(argument.clone(), |term, _| {
        Term::apply(term, [argument.clone()])
    });

    let bytes = to_bytes(&term).expect("the term is written");
    let restored = from_bytes::<Term>(&bytes).expect("the term is checked and restored");
    assert!(restored == term);

    let viewed = access::<ArchivedTerm>(&bytes).expect("the term is checked");
    let restored = Pooled::new()
        .restore::<Term>(viewed)
        .expect("the term is restored through a pool");
    assert!(restored == term);
}

/// A telescope of as many entries as a tall term has levels.
fn long_telescope() -> Telescope<()> {
    let sort = Term::type_at(Level::constant(0));

    Telescope::build(
        (0..u64::from(TALL))
            .map(|at| (Free::local(at, None), sort.clone()))
            .collect::<Vec<_>>(),
        (),
    )
}

/// A telescope is copied, compared and hashed, and its payload rewritten, in a loop: a native frame for each entry of one this long outruns a test's stack.
#[test]
fn a_long_telescope_is_copied_compared_and_hashed_on_a_small_stack() {
    let telescope = long_telescope();
    let hashed = |telescope: &Telescope<()>| {
        let mut hasher = DefaultHasher::new();
        telescope.hash(&mut hasher);
        hasher.finish()
    };

    let copied = telescope.clone();
    assert!(copied == telescope);
    assert_eq!(hashed(&copied), hashed(&telescope));
    assert!(telescope.map_terminal(|()| ()) == telescope);
}

/// A telescope is a chain of its own, one level an entry, which passes no term's node: its walks take their room at the field that holds the rest.
#[test]
fn a_long_telescope_is_written_checked_and_restored_on_a_small_stack() {
    let telescope = long_telescope();

    let bytes = to_bytes(&telescope).expect("the telescope is written");
    let restored =
        from_bytes::<Telescope<()>>(&bytes).expect("the telescope is checked and restored");
    assert!(restored == telescope);
}

/// The first bytes of an archive are those of the deepest node, so damage there is met at the bottom, and what the refusal is told as passes every level on its way out.
#[test]
fn a_tall_term_damaged_at_its_leaf_is_refused_on_a_small_stack() {
    let argument = Term::free_var(&Free::local(0, None));
    let term = (0..TALL).fold(argument.clone(), |term, _| {
        Term::apply(term, [argument.clone()])
    });
    let mut bytes = to_bytes(&term).expect("the term is written").to_vec();

    let refused = (0..64)
        .filter(|&at| {
            let kept = std::mem::replace(&mut bytes[at], 0xff);
            let refused = from_bytes::<Term>(&bytes).is_err();
            bytes[at] = kept;
            refused
        })
        .count();

    assert!(refused > 0, "no damage at the leaf was refused");
}

/// Two equal graphs built apart compare equal in the size of the graph, not of its tree. Each level here is the sum of the previous level with itself, so the tree doubles per level and twenty-two levels of it is four million pairs a path-by-path walk would have masked and compared one at a time; the walk remembers each pair of shared nodes it has entered, and answers in a few dozen.
#[test]
fn equal_graphs_compare_in_their_own_size() {
    let build = || {
        let mut level = Term::intrinsic(Intrinsic::Nat(Nat::new(1usize)));
        for _ in 0..22 {
            level = Term::intrinsic(Intrinsic::nat_add(level.clone(), level));
        }
        level
    };

    assert_eq!(build(), build());
}

/// `base` under sixty levels that each sum the one below with itself: a tree past anything a walk per path finishes, and a graph of sixty-one nodes.
fn doubled(base: Term, depth: usize) -> Term {
    let mut term = base;
    for _ in 0..depth {
        term = Term::intrinsic(Intrinsic::nat_add(term.clone(), term));
    }
    term
}

fn root_operands_shared(term: &Term) -> bool {
    let Subterm::Intrinsic(Intrinsic::NatAdd(left, right)) = term.as_ref() else {
        panic!("the walk changed the root: {term:?}");
    };
    Rc::ptr_eq(&left.inner, &right.inner)
}

/// A compound needle is sought once per node, since it has no cached bit to prune by: present at the base of a shared sum it is found, and absent the whole graph is searched in its own size.
#[test]
fn a_needle_is_sought_once_per_node() {
    let f = Free::local(0, Some("f"));
    let base = Term::apply(
        Term::free_var(&f),
        [Term::intrinsic(Intrinsic::Nat(Nat::new(1usize)))],
    );
    let absent = Term::apply(
        Term::free_var(&f),
        [Term::intrinsic(Intrinsic::Nat(Nat::new(2usize)))],
    );
    let term = doubled(base.clone(), 60);

    assert!(term.mentions_term(&base));
    assert!(!term.mentions_term(&absent));
}

/// A replacement is made once per node, and the graph it is made in stays a graph.
#[test]
fn a_replacement_is_made_once_per_node() {
    let f = Free::local(0, Some("f"));
    let base = Term::apply(
        Term::free_var(&f),
        [Term::intrinsic(Intrinsic::Nat(Nat::new(1usize)))],
    );
    let replacement = Term::intrinsic(Intrinsic::Nat(Nat::new(2usize)));

    let replaced = doubled(base.clone(), 60).replace_term(&base, &replacement);

    assert!(!replaced.mentions_free(&f));
    assert!(root_operands_shared(&replaced));
}

/// The shared level walk asks its hook once per node and depth: the one level at the base of a shared sum is asked once, and the graph stays a graph.
#[test]
fn a_shared_level_walk_asks_each_level_once_per_node() {
    let meta = UniverseMetaId(0);
    let term = doubled(Term::type_at(Level::meta(meta)), 60);
    let asked = Rc::new(std::cell::Cell::new(0));
    let counter = Rc::clone(&asked);

    let rewritten: Term = rewrite_universe_levels(&term, move |level| {
        counter.set(counter.get() + 1);
        level.substitute(|head| match head {
            LevelHead::Meta(found) if found == meta => Some(Level::zero()),
            _ => None,
        })
    })
    .expect("substituting a ground level cannot overflow");

    assert_eq!(asked.get(), 1);
    assert!(rewritten.universe_metas().is_empty());
    assert!(root_operands_shared(&rewritten));
}

/// The shared level walk rebuilds each node at its substituted levels. Over a term holding two levels under shared nodes, what it remembers of a node is what asking again would have answered, so the rewrite is the term written at the substituted levels, and still a graph.
#[test]
fn the_shared_level_walk_rebuilds_each_node_at_its_substituted_levels() {
    let x = Free::local(0, Some("x"));
    let (first, second) = (UniverseMetaId(0), UniverseMetaId(1));
    let base = |first: Level, second: Level| {
        Term::apply(
            Term::free_var(&x),
            [Term::type_at(first), Term::type_at(second)],
        )
    };
    let term = doubled(base(Level::meta(first), Level::meta(second)), 4);

    let shared: Term = rewrite_universe_levels(&term, move |level| {
        level.substitute(|head| match head {
            LevelHead::Meta(found) if found == first => Some(Level::zero()),
            LevelHead::Meta(found) if found == second => Some(Level::constant(1)),
            _ => None,
        })
    })
    .expect("substituting a ground level cannot overflow");

    assert_eq!(shared, doubled(base(Level::zero(), Level::constant(1)), 4));
    assert!(root_operands_shared(&shared));
}

/// Every walk this crate owns, over one doubling term — sixty levels, a tree no walk per path finishes and a graph of sixty-one nodes — answers in the graph's size, and each walk that rebuilds hands back a graph. A walk the crate adds joins this table, so one a change makes per-path again stalls its row here rather than waiting for a profile to find it; the fixtures above hold each walk's own contract beside it. `shift`, `instantiate` and the read of a binder's use run over the same sixty levels with a loose index at their base: `reach` prunes nothing of an open term, so only the node each remembers keeps them in the graph.
#[test]
fn every_walk_answers_a_doubling_term_in_its_own_size() {
    let x = Free::local(0, Some("x"));
    let y = Free::local(1, Some("y"));
    let meta = UniverseMetaId(0);
    let base = Term::apply(Term::free_var(&x), [Term::type_at(Level::meta(meta))]);
    let term = doubled(base.clone(), 60);
    let open = doubled(
        Term::apply(Term::free_var(&x), [Term::var(Var::bound(0))]),
        60,
    );
    let families = Registry {
        inducts: [(nominal("Wrap"), shaped(1, 0, &[Variance::Irrelevant]))].into(),
        ..Registry::default()
    };
    let wrapped = |level: u32| {
        Term::induct_type_at(
            nominal("Wrap"),
            [Level::constant(level)],
            [Term::intrinsic(Intrinsic::NatType)],
            Vec::<Term>::new(),
        )
    };

    // A run no concatenation fuses, under sixty that each hold the one below twice: `65 · 2⁶⁰` bytes, more than a machine word counts, and a list of `2⁶⁰` elements.
    let run = |bytes| Term::intrinsic(Intrinsic::Bytes(Binary::from_bytes(bytes)));
    let tower = || {
        (0..60).fold(run(vec![7; 65]), |below, _| {
            Term::intrinsic(Intrinsic::bytes_concat([below.clone(), below]))
        })
    };
    let (bytes, twin) = (tower(), tower());
    let ending = |value: &Term, last| {
        Term::intrinsic(Intrinsic::bytes_concat([value.clone(), run(vec![last])]))
    };
    let elements = Sequence::List(Term::intrinsic(Intrinsic::NatType));
    let list = (0..60).fold(
        Term::intrinsic(Intrinsic::List {
            element: Term::intrinsic(Intrinsic::NatType),
            items: vec![Term::free_var(&x)].into(),
        }),
        |below, _| {
            Term::intrinsic(Intrinsic::list_concat(
                Term::intrinsic(Intrinsic::NatType),
                [below.clone(), below],
            ))
        },
    );
    let (long, seam) = (Natural::from(65u128 << 60), Natural::from(65u128 << 59));
    let pieces = |start: &Natural, count: &Natural| {
        FreeMonoid::Bytes
            .measured_window(&bytes, start, count)
            .and_then(Result::ok)
            .map(|pieces| pieces.len())
    };

    let rows: Vec<(&str, bool)> = vec![
        ("equality", term == doubled(base.clone(), 60)),
        (
            "hashing",
            term.structural_hash() == doubled(base.clone(), 60).structural_hash(),
        ),
        (
            "hashing up to universes",
            term.hash_up_to_universes() == doubled(base.clone(), 60).hash_up_to_universes(),
        ),
        ("free variables", term.mentions().contains(x)),
        (
            "a telescope's free variables",
            Telescope::build([(Free::local(2, Some("t")), term.clone())], term.clone())
                .mentions()
                .contains(x),
        ),
        ("universe metavariables", term.universe_metas().len() == 1),
        ("a needle sought", term.mentions_term(&base)),
        (
            "a needle replaced",
            root_operands_shared(&term.replace_term(&base, &Term::free_var(&y))),
        ),
        (
            "hashing up to levels and sorts",
            term.hash_up_to_universes() == doubled(base.clone(), 60).hash_up_to_universes(),
        ),
        ("capture", root_operands_shared(&term.capture(&[&x]))),
        ("shift", root_operands_shared(&open.shift(1))),
        (
            "instantiate",
            root_operands_shared(&open.instantiate(&[&Term::free_var(&y)])),
        ),
        (
            "a binder's use read",
            Scope::close(Two, &[&x, &y], term.clone()).uses(0)
                && !Scope::close(Two, &[&x, &y], term.clone()).uses(1),
        ),
        (
            "level differences",
            term.level_differences(
                &doubled(
                    Term::apply(Term::free_var(&x), [Term::type_at(Level::zero())]),
                    60,
                ),
                |_| false,
                &(),
            )
            .is_some_and(|found| found.compared.len() == 1),
        ),
        (
            "level differences under a reading of the families",
            doubled(wrapped(0), 60)
                .level_differences(&doubled(wrapped(1), 60), |_| false, &families)
                .is_some_and(|found| found.compared.is_empty()),
        ),
        (
            "level differences pairing sorts",
            doubled(
                Term::sort_at(Quality::Meta(QualityMetaId(0)), Level::meta(meta)),
                60,
            )
            .level_differences(
                &doubled(
                    Term::sort_at(
                        Quality::Meta(QualityMetaId(1)),
                        Level::meta(UniverseMetaId(1)),
                    ),
                    60,
                ),
                |_| false,
                &PairingSorts,
            )
            .is_some_and(|found| found.compared.len() == 1 && found.sorts.len() == 1),
        ),
        (
            "the shared level rewrite",
            root_operands_shared(
                &rewrite_universe_levels(&term, move |level| {
                    level.substitute(|head| match head {
                        LevelHead::Meta(found) if found == meta => Some(Level::zero()),
                        _ => None,
                    })
                })
                .expect("substituting a ground level cannot overflow"),
            ),
        ),
        (
            "the universe metavariable substitution",
            root_operands_shared(
                &substitute_universe_metas(&term, move |found| {
                    Ok((found == meta).then(Level::zero))
                })
                .expect("substituting a ground level cannot overflow"),
            ),
        ),
        (
            "a byte string's length",
            FreeMonoid::Bytes.measure(&bytes) == Some(long.clone()),
        ),
        (
            "a list's length",
            FreeMonoid::List.measure(&list) == Some(Natural::from(1u64 << 60)),
        ),
        (
            "a length before an open tail",
            Sequence::Bytes.counted(&Term::intrinsic(Intrinsic::bytes_concat([
                bytes.clone(),
                Term::free_var(&y),
            ]))) == Some((long.clone(), Term::free_var(&y))),
        ),
        (
            "a window over the seam",
            pieces(&seam.monus(&Natural::one()), &Natural::from(2u8)) == Some(2),
        ),
        (
            "a window over all of it",
            pieces(&Natural::zero(), &long) == Some(1),
        ),
        (
            "the run an index falls in",
            FreeMonoid::List
                .holding(&list, &Natural::from((1u64 << 60) - 1))
                .and_then(Result::ok)
                .is_some_and(|held| held.levels.len() == 60 && held.at.is_zero()),
        ),
        (
            "whether a value is read to its end",
            FreeMonoid::Bytes.whole(&bytes),
        ),
        (
            "two values built apart, read together",
            matches!(
                fronts(&Sequence::Bytes, &bytes, &twin, false, &mut unpaid),
                Ok(Fronts::Equal)
            ),
        ),
        (
            "two values apart past what they share",
            matches!(
                fronts(
                    &Sequence::Bytes,
                    &ending(&bytes, 1),
                    &ending(&twin, 2),
                    true,
                    &mut unpaid
                ),
                Ok(Fronts::Apart)
            ),
        ),
        (
            "two lists read together",
            matches!(
                fronts(&elements, &list, &list, true, &mut unpaid),
                Ok(Fronts::Equal)
            ),
        ),
        (
            "what a list certainly holds",
            matches!(
                elements.spelled(&list),
                (found, true, None) if found.len() == 2
            ),
        ),
    ];

    for (walk, answered) in rows {
        assert!(answered, "{walk} over a doubling term lost its graph");
    }
}

/// A capture of local binders hands back a subterm with no local free unwalked: nothing in it is a binder's occurrence, and nothing in it is a loose index to shift. Counted in looks, since a memoized walk of the same subterm would hand back the same node.
#[test]
fn a_capture_of_local_binders_passes_over_a_closed_subterm() {
    let x = Free::local(0, Some("x"));
    let closed = doubled(Term::intrinsic(Intrinsic::Nat(Nat::new(1usize))), 60);
    let term = Term::tuple([closed, Term::free_var(&x)]);
    // Warmed, so the count below is the capture's alone: `reach` and the flags are filled once per node.
    let _ = term.reach();

    let before = looks();
    let captured = term.capture(&[&x]);
    let looked = looks() - before;

    assert!(!captured.mentions_free(&x));
    assert!(looked < 20, "the capture looked at {looked} nodes");
}

/// A scope is read for a binder's use in its size, and a closed subterm of its body is not read at all: the closed type a `let` states is where a tower's tree was.
#[test]
fn a_binders_use_is_read_without_entering_a_closed_subterm() {
    let x = Free::local(0, Some("x"));
    let y = Free::local(1, Some("y"));
    let closed = doubled(Term::intrinsic(Intrinsic::Nat(Nat::new(1usize))), 60);
    let scope = Scope::close(Two, &[&x, &y], Term::tuple([closed, Term::free_var(&x)]));
    let _ = scope.body().reach();

    let before = looks();
    let used = (scope.uses(0), scope.uses(1));
    let looked = looks() - before;

    assert_eq!(used, (true, false));
    assert!(looked < 20, "the read looked at {looked} nodes");
}

/// A family's instance is stamped on a node and on the nodes its parameters hold in one walk, so a chain whose every type names the one before it twice is stamped a node once and stays a chain.
#[test]
fn stamping_an_instance_keeps_a_shared_chain_linear() {
    let family = nominal("/T");
    let depth = 16;
    let chain = |universes: Universes| {
        (0..depth).fold(Term::intrinsic(Intrinsic::NatType), |inner, _| {
            Term::induct_type_at(
                family,
                universes.clone(),
                [inner.clone(), inner],
                Vec::<Term>::new(),
            )
        })
    };
    let instance = Universes::from(vec![Level::constant(1)]);

    let stamped = stamp_declaration_instance(
        &chain(Universes::default()),
        &BTreeSet::from([family]),
        &instance,
    );

    assert_eq!(stamped, chain(instance));
    assert_eq!(
        distinct_nodes(&stamped),
        depth + 1,
        "stamping an instance expanded the shared chain"
    );
}
