//! The hash up to levels and sorts is one for every spelling of a term apart in them alone, and tells two identities and two orders apart.

use {crate::*, curios_common::Qualifier, std::collections::BTreeMap};

fn local(index: u64) -> Term {
    Term::free_var(&Free::local(index, None))
}

fn global(name: &str) -> Term {
    Term::instance(
        Global::Authored(Qualifier::from([name])),
        Universes::default(),
    )
}

fn call(arguments: impl IntoIterator<Item = Term>) -> Term {
    Term::apply(global("f"), arguments)
}

fn level_meta(id: usize) -> Level {
    Level {
        constant: 0,
        atoms: BTreeMap::from([(LevelHead::Meta(UniverseMetaId(id)), 0)]),
    }
}

/// `f(x, sort, g<level>)`, a sort and an instance beside the local `x`.
fn at(x: &Term, sort: Term, level: Level) -> Term {
    let instance = Term::instance(
        Global::Authored(Qualifier::from(["g"])),
        Universes::levels(vec![level]),
    );
    call([x.clone(), sort, instance])
}

/// A sort at level zero, a level written out, an open level and an open sort are all one hash beside the same local, and so is an instance at any level: the elaborator finds a term whose levels are open by the spelling the certifier reads with them solved.
#[test]
fn two_spellings_apart_in_levels_and_sorts_alone_hash_alike() {
    let x = local(0);
    let first = at(&x, Term::type_at(Level::zero()), Level::zero());
    for (sort, level) in [
        (Term::type_at(Level::constant(1)), level_meta(0)),
        (Term::type_at(level_meta(1)), Level::constant(2)),
        (Term::prop(), level_meta(2)),
        (
            Term::sort_at(Quality::Meta(QualityMetaId(0)), level_meta(3)),
            Level::zero(),
        ),
    ] {
        let other = at(&x, sort, level);
        assert_eq!(first.hash_up_to_universes(), other.hash_up_to_universes());
    }
}

/// Which local a term holds and where it stands are told apart, as a metavariable's entries and their order are.
#[test]
fn two_locals_and_two_orders_hash_apart() {
    let (x, y) = (local(0), local(1));
    let sort = || Term::type_at(Level::zero());
    let spelled = |term: Term| term.hash_up_to_universes();
    let metavar =
        |spine: Vec<Term>| Term::metavar_birthed(MetavarId(0), MetavarOrigin::Hole, spine);

    assert_ne!(
        spelled(at(&x, sort(), Level::zero())),
        spelled(at(&y, sort(), Level::zero()))
    );
    assert_ne!(
        spelled(call([x.clone(), sort()])),
        spelled(call([sort(), x.clone()]))
    );
    assert_ne!(
        spelled(metavar(vec![x.clone(), sort()])),
        spelled(metavar(vec![sort(), x]))
    );
}

#[test]
fn a_spine_rewritten_hashes_as_one_built_from_its_entries() {
    let (x, y, z) = (local(0), local(1), Term::type_at(Level::zero()));
    let rewritten = MetavarSpine::from(vec![x.clone(), z.clone()])
        .rewritten(|_, _| false, |entry| (*entry == x).then(|| y.clone()))
        .expect("an entry is rewritten");
    assert_eq!(
        rewritten.unlevelled(),
        MetavarSpine::from(vec![y, z]).unlevelled()
    );
}

#[test]
fn a_term_holding_no_level_or_sort_is_hashed_by_its_structure() {
    let term = call([global("a"), local(0)]);
    assert_eq!(term.hash_up_to_universes(), term.structural_hash());
}
