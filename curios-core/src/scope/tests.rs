//! What the traversal modes cost over shared structure.

use {super::*, crate::*};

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
