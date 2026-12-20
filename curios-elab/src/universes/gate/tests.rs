use {
    super::*,
    curios_core::{Build, Intrinsic, Level, Term, UniverseParam},
};

// A walk once per occurrence would not end: the closed term is held, and the open one is refused.
#[test]
#[should_panic(
    expected = "escapes its universe parameter context: parameter index 0 is not below the 0 declared"
)]
fn universes_are_validated_once_per_node() {
    let mut value = Term::type_at(Level::param(UniverseParam(0)));
    for _ in 0..60 {
        value = Term::intrinsic(Intrinsic::nat_add(value.clone(), value));
    }

    validate_bound_universes(&value, 1, "doubled");
    validate_bound_universes(&value, 0, "doubled");
}
