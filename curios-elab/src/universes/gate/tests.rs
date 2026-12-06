use {
    super::*,
    curios_core::{Build, Intrinsic, Level, Term, UniverseParam},
};

#[test]
fn universes_are_validated_once_per_node() {
    let mut value = Term::type_at(Level::param(UniverseParam(0)));
    for _ in 0..60 {
        value = Term::intrinsic(Intrinsic::nat_add(value.clone(), value));
    }

    assert!(validate_bound_universes(&value, 1, "doubled").is_ok());
    assert!(validate_bound_universes(&value, 0, "doubled").is_err());
}
