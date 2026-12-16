//! A rank's key is one for every spelling of one α-class up to its levels and sorts, and its tie orders two of one key by their identities' ages and positions; the summary hashed whole tells two identities apart.

use {
    crate::*,
    curios_algebra::{Rank, Tie},
    curios_common::Qualifier,
    std::{any::Any, cmp::Ordering, collections::BTreeMap, rc::Rc},
};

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

fn ordering(this: &Term, that: &Term) -> Ordering {
    this.rank().cmp(&that.rank())
}

#[test]
fn two_spellings_apart_in_names_alone_share_a_key_and_a_repeated_name_does_not() {
    let (x, y, z) = (local(0), local(1), local(2));
    assert_eq!(
        call([x.clone(), y.clone()]).rank().key(),
        call([y.clone(), z]).rank().key()
    );
    assert_ne!(
        call([x.clone(), y]).rank().key(),
        call([x.clone(), x]).rank().key()
    );
}

#[test]
fn two_atoms_of_one_key_are_ordered_by_their_identities_ages() {
    let (x, y) = (local(0), local(1));
    assert_eq!(
        ordering(&call([x.clone()]), &call([y.clone()])),
        Ordering::Less
    );
    assert_eq!(ordering(&call([y]), &call([x])), Ordering::Greater);
}

#[test]
fn two_spellings_of_one_key_part_at_an_identitys_positions() {
    let (x, y) = (local(0), local(1));
    let (this, that) = (call([x.clone(), y.clone()]), call([y, x]));
    assert_eq!(this.rank().key(), that.rank().key());
    let order = ordering(&this, &that);
    assert_ne!(order, Ordering::Equal);
    assert_eq!(ordering(&that, &this), order.reverse());
}

#[test]
fn a_tie_is_read_to_the_first_entry_held_apart() {
    // `f(x, y, z)` against `f(x, y, w)`: one key, `x` and `y` alike, parted at the third identity by its age.
    let (x, y, z, w) = (local(0), local(1), local(2), local(3));
    let this = call([x.clone(), y.clone(), z]);
    let that = call([x, y, w]);
    assert_eq!(this.rank().key(), that.rank().key());
    assert_eq!(ordering(&this, &that), Ordering::Less);
}

/// A tie no term's rank holds: another caller's, of which a term's tie can read nothing.
#[derive(Debug)]
struct Foreign;

impl Tie for Foreign {
    fn tie(&self, _: &dyn Tie) -> Ordering {
        unreachable!("the test asks the term's tie of this one, and never this one's")
    }

    fn as_any(&self) -> &dyn Any {
        self
    }
}

#[test]
#[should_panic(expected = "a tie of another caller")]
fn a_terms_tie_against_another_callers_is_a_panic() {
    let term = call([local(0)]);
    let Rank::Tied(key, _) = term.rank() else {
        panic!("a term holding a local is ranked by its tie");
    };
    let _ = term.rank().cmp(&Rank::Tied(key, Rc::new(Foreign)));
}

#[test]
fn a_spines_order_is_part_of_a_metavariables_rank() {
    let (x, y) = (local(0), local(1));
    let this = Term::metavar_birthed(
        MetavarId(0),
        MetavarOrigin::Hole,
        vec![x.clone(), y.clone()],
    );
    let that = Term::metavar_birthed(MetavarId(0), MetavarOrigin::Hole, vec![y, x]);
    assert_eq!(this.rank().key(), that.rank().key());
    assert_ne!(ordering(&this, &that), Ordering::Equal);
}

#[test]
fn a_spine_rewritten_ranks_as_one_built_from_its_entries() {
    let (x, y, z) = (local(0), local(1), local(2));
    let rewritten = MetavarSpine::from(vec![x.clone(), z.clone()])
        .rewritten(|_, _| false, |entry| (*entry == z).then(|| y.clone()))
        .expect("an entry is rewritten");
    assert_eq!(
        *rewritten.ranked(),
        *MetavarSpine::from(vec![x, y]).ranked()
    );
}

fn level_meta(id: usize) -> Level {
    Level {
        constant: 0,
        atoms: BTreeMap::from([(LevelHead::Meta(UniverseMetaId(id)), 0)]),
    }
}

/// A sort at level zero, a level written out, an open level and an open sort are all one rank and one hash beside the same local, and so is an instance at any level: the elaborator orders a term whose levels are open where the certifier orders it with them solved, so a level solved must move nothing.
#[test]
fn two_spellings_apart_in_levels_and_sorts_alone_rank_and_hash_alike() {
    let x = local(0);
    let at = |sort: Term, level: Level| {
        let instance = Term::instance(
            Global::Authored(Qualifier::from(["g"])),
            Universes::levels(vec![level]),
        );
        call([x.clone(), sort, instance])
    };
    let first = at(Term::type_at(Level::zero()), Level::zero());
    for other in [
        at(Term::type_at(Level::constant(1)), level_meta(0)),
        at(Term::type_at(level_meta(1)), Level::constant(2)),
        at(Term::prop(), level_meta(2)),
        at(
            Term::sort_at(Quality::Meta(QualityMetaId(0)), level_meta(3)),
            Level::zero(),
        ),
    ] {
        assert_eq!(ordering(&first, &other), Ordering::Equal);
        assert_eq!(first.hash_up_to_universes(), other.hash_up_to_universes());
    }
    assert_eq!(
        Term::type_at(Level::zero()).rank(),
        Term::type_at(level_meta(0)).rank()
    );
}

/// One key for two terms apart in a local alone, and two hashes: the hash reads which local a term holds, where the key reads only where its locals stand.
#[test]
fn the_hash_up_to_universes_tells_two_locals_apart() {
    let (this, that) = (call([local(0)]), call([local(1)]));
    assert_eq!(this.rank().key(), that.rank().key());
    assert_ne!(this.hash_up_to_universes(), that.hash_up_to_universes());
}

#[test]
fn a_term_holding_no_identity_level_or_sort_is_ranked_and_hashed_by_its_structure() {
    let term = call([global("a")]);
    assert!(matches!(term.rank(), Rank::One(hash) if hash == term.structural_hash()));
    assert_eq!(term.hash_up_to_universes(), term.structural_hash());
}
