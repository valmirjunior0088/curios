//! A host call as a term: a description whose declaration and operands are all it is, so two calls of one row are one where their operands convert, to each checker alike.

use crate::test_support::*;

/// The declarations every claim below is stated over: a row called through two definitions, and through one over an operand that converts with its binder without being it.
const CALLS: &str = r#"
    use /std/{Nat, Eq, Io}
    foreign ask(Nat) -> Nat;
    def id(n: Nat) -> Nat => n;
    def one(n: Nat) -> Io(Nat) => ask(n);
    def two(n: Nat) -> Io(Nat) => ask(n);
    def through(n: Nat) -> Io(Nat) => ask(id(n));
"#;

/// Two definitions that unfold to one host call are one, as posed, applied and under a binder, and so is one whose operand converts with the other's: the certifier held two calls one only where nothing had unfolded either side.
#[test]
fn two_calls_of_one_row_over_operands_that_convert_are_one() {
    for claim in [
        "def same: Eq()(one, two) = Eq/refl();",
        "def same(n: Nat) -> Eq()(one(n), two(n)) => Eq/refl();",
        "def same: Eq()((n: Nat) => ask(n), (n: Nat) => ask(n)) = Eq/refl();",
        "def same: Eq()(one, through) = Eq/refl();",
    ] {
        let source = format!("{CALLS}\n{claim}\n/std/print(\"ok\")");
        assert_eq!(typecheck(&source), Ok(()), "{claim}");
    }
}
