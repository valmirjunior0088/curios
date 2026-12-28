//! List and binary spreads: the segments they concatenate, and the operands they hoist.

use crate::test_support::*;

#[test]
fn list_spread_concats_segments() {
    // `[1, ..xs, 4]` splices `xs` between the literal runs. The non-commutative foldr probe (see `a_recursion_on_a_lists_tail_is_a_right_fold`) distinguishes the spliced order `[1, 2, 3, 4]` from any permutation or grouping artifact.
    let source = r#"
        use /std/{Str, Nat, List, Io}
        def xs : List(Nat) = [2, 3];
        def ys : List(Nat) = [1, ..xs, 4];
        def digits_of(l : List(Nat)) -> Nat =>
            match l
            | [] => 0
            | [h, ..t] => Nat/add(Nat/mul(digits_of(t), 10), h)
            end;
        def digits : Nat = digits_of(ys);
        def entry() -> /std/Io({}) =>
            let _ = /std/print(Nat/to_str(digits))!;
            /std/Io/pure(());
        entry()
        "#;
    assert_eq!(run(source), b"4321");
}

#[test]
fn list_spread_identity_and_multi() {
    // `[..xs]` is an identity copy (reduction collapses the lone operand), and spreads repeat: `[..ys, ..ys]` doubles the sequence in written order.
    let source = r#"
        use /std/{Str, Nat, List, Io}
        def xs : List(Nat) = [2, 3];
        def ys : List(Nat) = [..xs];
        def zs : List(Nat) = [..ys, ..ys];
        def digits_of(l : List(Nat)) -> Nat =>
            match l
            | [] => 0
            | [h, ..t] => Nat/add(Nat/mul(digits_of(t), 10), h)
            end;
        def digits : Nat = digits_of(zs);
        def entry() -> /std/Io({}) =>
            let _ = /std/print(Nat/to_str(digits))!;
            /std/Io/pure(());
        entry()
        "#;
    assert_eq!(run(source), b"3232");
}

#[test]
fn list_spread_borrows_expected_element_type() {
    // The `ListConcat` bidirectionality case in `elaborate_intrinsic`: checking `[1, ..xs]` against `List(Int)` must solve the lowering-minted element slot from the expected type BEFORE the literal chunk elaborates, so the unsigned `1` lands at `Int`. Without the borrow, `1` would default-solve the slot to `Nat` and this program would be rejected.
    let source = r#"
        use /std/{Str, Nat, Int, List, Io}
        def xs : List(Int) = [-1, +2];
        def ys : List(Int) = [1, ..xs];
        def entry() -> /std/Io({}) =>
            let _ = /std/print(Nat/to_str(List/length(ys)))!;
            /std/Io/pure(());
        entry()
        "#;
    assert_eq!(run(source), b"3");
}

#[test]
fn list_spread_of_non_list_is_rejected() {
    // A spread operand must itself be a list of the element type — `..2` in a `List(Nat)` literal is an ordinary type mismatch (Nat vs List(Nat)).
    let source = r#"
        use /std/{Str, Nat, List, Io}
        def bad : List(Nat) = [1, ..2];
        def entry() -> /std/Io({}) =>
            let _ = /std/print("unreachable")!;
            /std/Io/pure(());
        entry()
        "#;
    let report = error(source);
    assert!(report.contains("type mismatch"), "{report}");
}

#[test]
fn list_spread_element_type_clash_is_rejected() {
    let source = r#"
        use /std/{Str, Nat, List, Io}
        def ss : List(Str) = ["a"];
        def bad : List(Nat) = [..ss];
        def entry() -> /std/Io({}) =>
            let _ = /std/print("unreachable")!;
            /std/Io/pure(());
        entry()
        "#;
    let report = error(source);
    assert!(report.contains("type mismatch"), "{report}");
}

#[test]
fn list_spread_operand_hoists_bangs() {
    // A bang inside a spread operand hoists into the enclosing region exactly like one inside a plain element — the literal is collected, not sealed.
    assert_eq!(
        run(r#"
        use /std/{Str, Nat, List, Io}
        def digits_of(l : List(Nat)) -> Nat =>
            match l
            | [] => 0
            | [h, ..t] => Nat/add(Nat/mul(digits_of(t), 10), h)
            end;
        def prog() -> Io({}) =>
            let ys : List(Nat) = [1, ..Io/pure([2, 3])!, 4];
            let digits : Nat = digits_of(ys);
            let wrote = /std/print(Nat/to_str(digits))!;
            Io/pure(());
        prog()
        "#),
        b"4321"
    );
}

#[test]
fn bytes_spread_concats_segments() {
    // `0x[0x01, ..b, 0x04]` splices the bytes of `b` between the literal runs, and the glued suffix chain admits a call operand (`\..Bytes/slice(...)`).
    let source = r#"
        use /std/{Nat, Bytes, Io, Proc}
        def b : Bytes = 0x[0x02, 0x03];
        def entry() -> /std/Io({}) =>
            let _ = Io/Try/run(Io/write(Proc/stdout, 0x[0x01, ..b, 0x04, ..Bytes/slice(b, 1, 1)]))!;
            /std/Io/pure(());
        entry()
        "#;
    assert_eq!(run(source), b"\x01\x02\x03\x04\x03");
}

#[test]
fn bytes_spread_identity_and_multi() {
    let source = r#"
        use /std/{Bytes, Io, Proc}
        def b : Bytes = 0x[0x48, 0x65];
        def c : Bytes = 0x[..b];
        def entry() -> /std/Io({}) =>
            let _ = Io/Try/run(Io/write(Proc/stdout, 0x[..c, ..c]))!;
            /std/Io/pure(());
        entry()
        "#;
    assert_eq!(run(source), b"HeHe");
}

#[test]
fn bytes_spread_of_non_bytes_is_rejected() {
    // A spread operand must itself be a `Bytes` — a list is an ordinary type mismatch.
    let source = r#"
        use /std/{Str, Nat, List, Bytes, Io}
        def xs : List(Nat) = [1, 2];
        def bad : Bytes = 0x[0x00, ..xs];
        def entry() -> /std/Io({}) =>
            let _ = /std/print("unreachable")!;
            /std/Io/pure(());
        entry()
        "#;
    let report = error(source);
    assert!(report.contains("type mismatch"), "{report}");
}

#[test]
fn bytes_spread_operand_hoists_bangs() {
    // The `Bytes` sibling of `list_spread_operand_hoists_bangs`, through the dedicated `Intrinsic::Bytes` collect arm — the glued `!` binds to the operand.
    assert_eq!(
        run(r#"
        use /std/{Bytes, Io, Proc}
        def prog() -> Io({}) =>
            let out : Bytes = 0x[0x3e, ..Io/pure(0x[0x68, 0x69])!, 0x3c];
            let wrote = Io/Try/run(Io/write(Proc/stdout, out))!;
            Io/pure(());
        prog()
        "#),
        b">hi<"
    );
}
