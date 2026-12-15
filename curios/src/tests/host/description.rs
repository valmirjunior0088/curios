//! A host call as a term: a description whose declaration and operands are all it is, so two calls of one row are one where their operands convert, to each checker alike.

use crate::test_support::*;

/// The declarations every claim below is stated over: a `File`'s `Io/close` called through two definitions, and through one over an operand that converts with its binder without being it.
const CALLS: &str = r#"
    use /std/{Eq, Io, File}
    let id(@s: Io/Scope, f: File(s)) -> File(s) => f;
    let one(@s: Io/Scope, f: File(s)) -> Io({}) => Io/close(f);
    let two(@s: Io/Scope, f: File(s)) -> Io({}) => Io/close(f);
    let through(@s: Io/Scope, f: File(s)) -> Io({}) => Io/close(id(f));
"#;

/// Two definitions that unfold to one host call are one, as posed, applied and under a binder, and so is one whose operand converts with the other's: the certifier held two calls one only where nothing had unfolded either side.
#[test]
fn two_calls_of_one_row_over_operands_that_convert_are_one() {
    for claim in [
        "let same: Eq()(one, two) = Eq/refl();",
        "let same(@s: Io/Scope, f: File(s)) -> Eq()(one(f), two(f)) => Eq/refl();",
        "let same(s: Io/Scope) -> Eq()((f: File(s)) => Io/close(f), (f: File(s)) => Io/close(f)) => Eq/refl();",
        "let same: Eq()(one, through) = Eq/refl();",
    ] {
        let source = format!("{CALLS}\n{claim}\n/std/print(\"ok\")");
        assert_eq!(typecheck(&source), Ok(()), "{claim}");
    }
}
