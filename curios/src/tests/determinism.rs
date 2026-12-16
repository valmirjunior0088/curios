//! A compile's outputs follow its program and nothing else: every map the compiler keeps draws its keys anew, so two compiles of one program walk their maps in two orders, and what each hands back, a module's bytes or a refusal's report, is held alike, as `documentation/design/a-measured-figure-is-counted-where-it-can-be-and-gated-only-where-it-repeats.md` states of a map's order.

use {
    crate::test_support::*,
    curios_wasm::{Names, to_bytes},
};

/// A program compiles to the same bytes each time, its names among them: the five structural fixtures reach every stage, each of their maps drawn apart in the two compiles.
#[test]
fn a_program_compiles_to_the_same_bytes_each_time() {
    for (label, source) in [
        ("lcg", LCG),
        ("trees", TREES),
        ("function-only", FUNCTION_ONLY),
        ("higher-order", HIGHER_ORDER),
        ("direct/escaping", DIRECT_ESCAPING),
    ] {
        let [first, second] = [(), ()].map(|()| {
            to_bytes(&compile_raw(source), Names::Written)
                .expect("the module keeps to its engines' limits")
        });
        assert!(
            first == second,
            "{label} compiled to other bytes the second time"
        );
    }
}

/// A refused program reports alike each time: a goal's scope and the candidates that fit it, and errors at three items, two of them suggesting a name.
#[test]
fn a_refused_program_reports_alike_each_time() {
    for source in [
        "use /std/{Nat, Str, Bool}\nlet f(a: Nat, b: Str, c: Bool, d: Nat) -> Nat => ?;\n/std/print(\"x\")\n",
        "use /std/{Nat, Str, List}\nlet x: Nat = \"a\";\nlet y: Str = List/lenght([1, 2]);\nlet z: Nat = Nat/ad(1, 2);\n/std/print(\"x\")\n",
    ] {
        assert_eq!(error(source), error(source), "{source}");
    }
}
