//! What may be matched on: tuples, structs, opaque families, and an effectful scrutinee.

use {crate::test_support::*, curios_native::test_support::*};

#[test]
fn opaque_inductive_is_usable_through_declaring_module_api() {
    let source = r#"
        use /std/{Nat}
        pub mod Secret {
            use /std/{Nat}
            pub induct T : Type
            | wrap(Nat)
            end
            pub def make(n : Nat) -> T => T/wrap(n);
            pub def reveal(t : T) -> Nat =>
                match t
                | wrap(n) => n
                end;
        }
        /std/print(Nat/to_str(Secret/reveal(Secret/make(7))))
        "#;

    assert_eq!(run(source), b"7");
}

#[test]
fn opaque_inductive_empty_elimination_is_private() {
    let source = r#"
        use /std/{Nat}
        pub mod Secret {
            use /std/{Nat}
            pub induct T : Type
            | wrap(Nat)
            end
            pub def make(n : Nat) -> T => T/wrap(n);
        }
        def reveal(t : Secret/T) -> Nat => match t end;
        /std/print(Nat/to_str(reveal(Secret/make(7))))
        "#;

    let error = error(source);
    assert!(
        error.contains("only the module of `Secret/T` and those below may see inside it"),
        "unexpected error: {error}"
    );
}

// A tuple value used as a match target directly — no constructor tag at all — desugars to plain projection, never a core `Match` node.
#[test]
fn tuple_match_target_projects_fields() {
    let source = r#"
        use /std/{Nat}
        def f(p : { Nat, Nat }) -> Nat =>
            match p
            | (x, y) => x + y
            end;
        /std/print(Nat/to_str(f((3, 4))))
        "#;

    assert_eq!(run(source), b"7");
}

// A struct value used as a match target directly, including field-punning.
#[test]
fn struct_match_target_projects_fields() {
    let source = r#"
        use /std/{Nat}
        pub struct Pair(A : Type, B : Type) : pub Type { fst : A, snd : B }
        def f(p : Pair(Nat, Nat)) -> Nat =>
            match p
            | Pair { fst, snd } => fst + snd
            end;
        /std/print(Nat/to_str(f(Pair { fst = 3, snd = 4 })))
        "#;

    assert_eq!(run(source), b"7");
}

// A struct match-arm pattern takes the structure's representation apart, so outside the declaring module's subtree it is refused in the representation's words, as a family's pattern is, and not by the projections it reads its fields with (`structs/visibility.rs` holds a pattern that reads no field).
#[test]
fn struct_arm_privacy_is_enforced() {
    let source = r#"
        use /std/{Nat}
        mod Celsius {
            use /std/{Nat}
            pub struct Celsius : Type { Nat }
            pub def of_nat(n : Nat) -> Celsius => Celsius { n };
        }
        def c : Celsius/Celsius = Celsius/of_nat(42);
        match c
        | Celsius/Celsius { n } => /std/print(Nat/to_str(n))
        end
        "#;

    let error = error(source);
    assert!(
        error.contains("only the module of `Celsius/Celsius` and those below may see inside it"),
        "unexpected error: {error}"
    );
}

#[test]
fn effectful_match_scrutinee_runs_once() {
    let source = r#"
        use /std/{File, Path, Io}
        use /std/ops/{Monad}
        def entry() -> /std/Io({}) =>
            match Io/Try/run(Io/Try/scope((s) => let f = File/open(s, Path/of_str("log.txt"), File/Mode/append())!; Io/write(f, /std/Str/to_bytes("x"))))!
            | success(_) => /std/print("ok")
            | failure(_) => /std/print("error")
            end;
        entry()
        "#;

    let (system, io) = MockHost::builder().build();
    run_text(source, system).expect("expected result");
    assert_eq!(io.output(), b"ok");
    assert_eq!(io.file(b"log.txt"), Some(b"x".to_vec()));
}

// Whether a match with no head evaluates its guards lazily has no test at this layer: a condition is a `Bool`, no function returning one performs an effect, and evaluating a *pure* condition twice, or not at all, is unobservable by any means the language offers. What is observable is the emitted shape, and that is `tests::codegen`'s to state.

// A headed inductive match with a `| _ =>` catch-all: enumerated constructors take their arm, everything else the default. Tainted by the host's argument count so it runs as wasm.
#[test]
fn inductive_match_catch_all_covers_unenumerated_constructors() {
    let source = r#"
        use /std/{Option, Nat, List, Proc}
        def f(o : Option(Nat)) -> Nat =>
            match o
            | some(x) => x + 10
            | _ => 99
            end;
        def entry() -> /std/Io({}) =>
            let z = List/length(Proc/args()!);
            /std/print(Nat/to_str((f(Option/some(5)) + f(Option/none())) + z));
        entry()
        "#;

    // some(5) → 15 via its arm; none() → 99 via the catch-all; 15 + 99 = 114.
    assert_eq!(run(source), b"114");
}

// An arm naming no constructor of the scrutinee's type is told which it has, each as a pattern writes it — a plain payload as `_`, a hidden one left out.
#[test]
fn an_arm_naming_no_constructor_is_told_which_there_are() {
    let nullary = error(
        r#"
        use /std/{Nat, Ordering}
        def f(o : Ordering) -> Nat => match o | less() => 0 end;
        /std/print(Nat/to_str(f(Ordering/lt())))
        "#,
    );
    assert!(
        nullary.contains("`less` is no constructor of")
            && nullary.contains("its constructors: lt(), eq(), gt()"),
        "unexpected error: {nullary}"
    );

    let payloads = error(
        r#"
        use /std/{Nat}
        induct Sized(T : Type) : (length : Nat) -> pub Type
        | empty() : (0)
        | push(@n : Nat, head : T, tail : Sized(T)(n)) : (n + 1)
        end
        def f(@n : Nat, s : Sized(Nat)(n)) -> Nat => match s | cons(@m, h, t) => h end;
        /std/print("no")
        "#,
    );
    assert!(
        payloads.contains("its constructors: empty(), push(_, _)"),
        "unexpected error: {payloads}"
    );
}

// A match with no arms eliminates a type with no constructors and nothing else, so over a carrier it says that rather than naming constructors nobody wrote.
#[test]
fn a_match_with_no_arms_over_a_carrier_says_what_it_eliminates() {
    let error = error(
        r#"
        use /std/{Nat}
        def f(n : Nat) -> Nat => match n end;
        /std/print(Nat/to_str(f(1)))
        "#,
    );
    assert!(
        error.contains("a match with no arms matches a value of a type with no constructors")
            && error.contains("scrutinee: `Nat`"),
        "unexpected error: {error}"
    );
}

// A family reached through an alias of its former is the family a match eliminates: `Opt` is `Option`'s η-form, and `Opt(Nat)` the node whose cases the match reads.
#[test]
fn a_family_reached_through_an_alias_of_its_former_is_matched() {
    let source = r#"
        use /std/{Nat, Option, print}
        def Opt: (Type) -> Type = Option;
        def unwrap(o: Opt(Nat)) -> Nat => match o | some(x) => x | none() => 0 end;
        print(Nat/to_str(unwrap(Option/some(5)) + unwrap(Option/none())))
        "#;

    assert_eq!(run(source), b"5");
}

// A family with parameters and indices is built and matched at its two calls, `Tag(Nat)(0)`, the parameters' list and the indices' each filling a group of its own.
#[test]
fn an_indexed_family_is_built_and_matched_at_its_two_calls() {
    let source = r#"
        use /std/{Nat, print}
        induct Tag(T: Type): (n: Nat) -> pub Type
        | only(x: T): (0)
        end
        def a: Tag(Nat)(0) = Tag/only(7);
        print(Nat/to_str(match a | only(x) => x end))
        "#;

    assert_eq!(run(source), b"7");
}
