//! Successful payloads, declared embeddings and first-failure sequencing.

use crate::test_support::*;

/// A written function reads its Test monad from the result, and Io embeds through its declared edge.
#[test]
fn a_function_returning_test_sequences_assertions_and_io() {
    assert_eq!(
        run_tests_program(
            r#"
        use /std/{Io, Test, print}
        let check() -> Test({}) =>
            let _ = Test/assert("the first check holds", true)!;
            let _ = print("before|")!;
            let _ = Io/yield()!;
            let _ = Test/assert("the check after the yield holds", true)!;
            Test/assert("the last check holds", true);
        test checked => check();
        ()
    "#
        ),
        b"before|/checked: passed\n"
    );
}

#[test]
fn a_failed_assertion_skips_the_remaining_test_continuations() {
    assert_eq!(
        run_tests_program(
            r#"
        use /std/{Test, print}
        test sequence =>
            let _ = Test/assert("the first step holds", true)!;
            let _ = Test/assert("the second step fails", false)!;
            let _ = print("unreached")!;
            Test/assert("the step past the failure holds", true);
        test afterward => Test/assert("it holds", true);
        ()
    "#
        ),
        b"/sequence: failed\n  the second step fails\n/afterward: passed\n"
    );
}

#[test]
fn a_try_that_fails_in_a_test_fails_it_with_its_error() {
    assert_eq!(
        run_tests_program(
            r#"
        use /std/{Nat, Str, Io, Test, print}
        use /std/Io/{Try}
        use /std/ops/{Monad}
        let io_error() -> Try(Str, Nat) => Try/raise("io error");
        test first =>
            let _ = io_error()!;
            Monad/lift(print("unreached"));
        ()
    "#
        ),
        b"/first: failed\n  io error\n"
    );
}

#[test]
fn a_test_declaration_requires_a_terminal_unit_payload() {
    let refusal = tests_error(
        r#"
        use /std/{Nat, Test}
        test not_terminal => Test/pure(42);
        ()
    "#,
    );
    assert!(refusal.contains("type mismatch"), "{refusal}");
}

#[test]
fn successful_payloads_flow_through_binding_and_identity_lifting() {
    assert_eq!(
        run_tests_program(
            r#"
        use /std/{Nat, Test}
        let answer() -> Test(Nat) =>
            let first = Test/pure(20)!;
            Test/pure(first + 1);
        let check() -> Test({}) =>
            let value = answer()!;
            let _ = Test/equal(value, 21)!;
            Test/assert("the value doubles to forty-two", value * 2 == 42);
        test checked => check();
        ()
        "#
        ),
        b"/checked: passed\n"
    );
}

#[test]
fn a_test_can_inspect_expected_errors_as_data() {
    assert_eq!(
        run_tests_program(
            r#"
        use /std/{Nat, Str, Io, Test}
        use /std/Io/{Try}
        let refused() -> Try(Str, Nat) => Try/raise("expected refusal");
        let check() -> Test({}) =>
            let outcome = Try/run(refused())!;
            match outcome
            | success(_) => Test/fail("unexpected success")
            | failure(why) => Test/equal(why, "expected refusal")
            end;
        test checked => check();
        ()
        "#
        ),
        b"/checked: passed\n"
    );
}
