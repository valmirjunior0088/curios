//! What the traversal modes cost over shared structure.

use {super::*, crate::*, curios_common::Qualifier};

/// **The universe-erased projection visits a shared subterm once**, which is the detector for a projection walking a DAG as the tree it expands to.
///
/// The elaborator keys a stuck term through [`project_erased_universes`] at every lookup — a case equation's key, the reduction cache's door across instances — and a reduct is a DAG whose tree expansion doubles per level. Unmemoized, the projection walks `2ⁿ` while the unit counter — which prices transitions and constructions, not re-walks of one node — sees a linear program, so a bound over a computed binary numeral has linear units and an exponential wall clock no budget can refuse.
///
/// **Read off the sharing the projection keeps rather than timed, so the defect fails it instead of running it.** A timed detector — a bound over a widening `BigNat` subject — binds a width to a machine: against the defect, sixteen further bits grind a workstation to a halt, and eight are too few to clear the fixed cost of the check around them. Here sixteen levels of self-application are a 17-node DAG with `2¹⁶` paths to its leaf — an instance, since a subterm with no universe data is not walked by this projection at all. Walked once, each node is rebuilt once, and both operands of every application in the projection are one node; walked once per path, each path rebuilds its own — milliseconds and a few megabytes either way, on any machine. Reproduce by setting `erasing_universes`'s memo to `Memo::None`.
#[test]
fn the_erased_projection_visits_a_shared_subterm_once() {
    let mut term = Term::instance(
        Global::Authored(Qualifier::from(["x"])),
        vec![Level::constant(0)],
    );
    for _ in 0..16 {
        term = Term::apply(term.clone(), [term]);
    }

    let mut projected = project_erased_universes(&term);
    for _ in 0..16 {
        let Subterm::Apply(Apply { head, arguments }) = &*projected else {
            panic!("the projection keeps the term's shape");
        };
        assert_eq!(
            head.identity(),
            arguments[0].term.identity(),
            "a shared subterm was walked once per path through it"
        );
        projected = head.clone();
    }
}

/// **A parameter its instance states no argument for is refused**, a level's and a sort's alike, at an instance that states no sort as at one that states too few: left as it stands, it would name the reader's own parameter of that index. The control is an instance wide enough, which states each.
#[test]
fn a_parameter_its_instance_has_no_argument_for_is_refused() {
    let sort = |quality: Quality, level: Level| Term::from(Subterm::Sort(Sort { quality, level }));
    let at_level = sort(Quality::Type, Level::param(UniverseParam(1)));
    let at_quality = sort(Quality::Param(QualityParam(1)), Level::constant(0));
    let narrow = Universes {
        levels: vec![Level::constant(0)],
        qualities: vec![Quality::Type],
    };
    let wide = Universes {
        levels: vec![Level::constant(0), Level::constant(3)],
        qualities: vec![Quality::Type, Quality::Prop],
    };

    assert_eq!(
        instantiate_universes(&at_level, &narrow),
        Err(UniverseError::EscapingLevel)
    );
    assert_eq!(
        instantiate_universes(&at_quality, &narrow),
        Err(UniverseError::EscapingQuality)
    );
    assert_eq!(
        instantiate_universes(&at_quality, &Universes::default()),
        Err(UniverseError::EscapingQuality)
    );
    assert_eq!(
        instantiate_universes(&at_level, &wide),
        Ok(sort(Quality::Type, Level::constant(3)))
    );
    assert_eq!(
        instantiate_universes(&at_quality, &wide),
        Ok(sort(Quality::Prop, Level::constant(0)))
    );
}
