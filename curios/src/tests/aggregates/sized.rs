//! The bound a read of a sized list's list carries past its count, which nothing fills. The rest of `/std/List/Sized` — its list read under its count, the list round trip and `zip` — is its own tests'.

use crate::test_support::*;

// Past the count the bound the count carries onto the list reduces to `False`, and nothing fills it: the report names `List/get`'s binder.
#[test]
fn a_read_of_the_list_past_its_count_is_refused_by_the_bound() {
    let source = r#"
        use /std/{List, Nat, Str}
        def v: List/Sized(Nat, 2) = List/Sized/cons(10, List/Sized/cons(20, List/Sized/nil()));
        /std/print(Nat/to_str(List/get(v.list, 2)))
        "#;

    assert!(
        error(source).contains("the bound `ok` of `List/get` was not discharged"),
        "the refusal names the bound's binder"
    );
}
