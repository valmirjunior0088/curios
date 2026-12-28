//! Resolving a goal through a superclass edge of a `use` binder in scope, an edge's scope over the fields of its own concept, and a literal's laws over the edge it writes.

use {crate::test_support::*, curios_common::fill};

// A superclass edge resolved by projection: inside `same`, the goal `Equal(A)` has a bound-variable head (no table entry), so it is solved by projecting the local `use Ordered(A)` binder's (anonymous) superclass field, keyed by index. The `use Ordered(A)` slot itself resolves through the table to the `Ordered(Nat)` witness, whose own omitted superclass field resolves to the `Equal(Nat)` witness — no field names a witness anywhere.
#[test]
fn superclass_projection_resolves() {
    let source = r#"
        use /std/{Nat, Bool, Ordering}
        pub concept Equal(A : Type) : pub Type {
            eql(A, A) -> Bool
        }
        pub concept Ordered(A : Type) : pub Type {
            use Equal(A),
            cmp(A, A) -> Ordering
        }
        satisfy Equal(Nat) {
            eql(a, b) => a == b
        }
        satisfy Ordered(Nat) {
            cmp(a, b) => Ordering/lt()
        }
        pub def same(@A : Type, use Ordered(A), x : A, y : A) -> Bool => Equal/eql(x, y);
        def n : Nat = 3;
        /std/print(Bool/to_str(same(n, n)))
        "#;

    assert_eq!(run(source), b"true");
}

// The prelude `Ord` concept resolves, and its `Eql` superclass is reachable by projection from an `Ord` in scope.
#[test]
fn prelude_ord_superclass_projects() {
    let source = r#"
        use /std/{Nat, Bool}
        use /std/ops/{Eql, Ord}
        pub def equal(@A : Type, use Ord(A), x : A, y : A) -> Bool => Eql/eql(x, y);
        def n : Nat = 4;
        /std/print(Bool/to_str(equal(n, n)))
        "#;

    assert_eq!(run(source), b"true");
}

// A higher-kinded superclass: inside the generic function the goal `Monad(M)` (M a bound variable) resolves by projecting the superclass field of the local `use MonadPlus(M)` binder. The witness's own omitted `monad` field resolves through the table to the std `Monad(Option)` witness — a higher-kinded auto-fill.
#[test]
fn higher_kinded_superclass_projects() {
    let source = r#"
        use /std/{Nat, Str, Option}
        use /std/ops/{Monad}
        pub concept MonadPlus(M : (Type) -> Type) : Type {
            use Monad(M),
            empty(@A : Type) -> M(A)
        }
        satisfy MonadPlus(Option) {
            empty(@A) => Option/none()
        }
        pub def wrap(@M : (Type) -> Type, use MonadPlus(M), m : M(Nat)) -> M(Nat) =>
            Monad/bind(m, (x) => Monad/pure(x));
        def o : Option(Nat) = wrap(Option/some(11));
        /std/print(Nat/to_str(Option/unwrap_or(o, 0)))
        "#;

    assert_eq!(run(source), b"11");
}

// A function telescope puts a `use` premise into the witness scope of every *later domain*, so a later parameter's type may name the premise's methods (`binding`'s `assume_slot`). A concept's field telescope does the same: the edge declared one field above is in scope while `injective`'s type elaborates, so `Encoded/encode`'s own `use` premise resolves to it rather than going unfound. The two are one construct in `documentation/language.md`, and this is where they agree — the witness below then writes no encoding at all, since there is only the edge's.
#[test]
fn a_superclass_edge_is_in_scope_for_a_later_field_type() {
    let source = r#"
        use /std/{Bytes, Eq, Str}
        pub concept Encoded(A : Type) : pub Type {
            encode(A) -> Bytes
        }
        pub concept Keyed(A : Type) : pub Type {
            use Encoded(A),
            injective(a : A, b : A, same : Eq()(Encoded/encode(a), Encoded/encode(b))) -> Eq()(a, b)
        }
        satisfy Encoded(Str) {
            encode = Str/to_bytes
        }
        satisfy Keyed(Str) {
            injective(a, b, same) => Str/eq_of_bytes(a, b, same)
        }
        /std/print("resolved")
        "#;

    assert_eq!(run(source), b"resolved");
}

// A superclass edge has no name: lowering gives its field no label, so no projection reaches it, and a concept is free to declare a field of the spelling an edge once had.
#[test]
fn a_superclass_edge_is_reached_by_no_label() {
    let projected = r#"
        use /std/{Nat, Bool, Str, print}
        use /std/ops/{Eql, Ord}
        def peek(@A: Type, o: Ord(A)) -> Eql(A) => o._super0;
        print("no")
        "#;

    let message = error(projected);
    assert!(
        message.contains("`Ord` has no method `_super0`"),
        "got: {message}"
    );

    let declared = r#"
        use /std/{Nat, Bool, Str, print}
        pub concept Base(A: Type): pub Type {
            base: Nat
        }
        pub concept Over(A: Type): pub Type {
            use Base(A),
            _super0: Nat
        }
        satisfy Base(Nat) {
            base = 1
        }
        satisfy Over(Nat) {
            _super0 = 2
        }
        def own(@A: Type, o: Over(A)) -> Nat => o._super0;
        print(Nat/to_str(Over/_super0(@Nat)))
        "#;

    assert_eq!(run(declared), b"2");
}

// A literal's law is stated over the superclass slot it writes, a hidden member of the value like any other: a `Hash/Key(Nat)` written over an encoding that sends every key to one string cannot borrow the law the registered encoding proves, which is what `/std/Map` would otherwise merge two keys under.
#[test]
fn a_literals_law_is_stated_over_the_superclass_it_writes() {
    let source = r#"
        use /std/{Nat, Bytes, Hash}
        def flat: Hash(Nat) = Hash { hash(n) => 0x[] };
        def _forged: Hash/Key(Nat) = Hash/Key { use flat, use _, mono = Nat/hash/mono };
        /std/print("")
        "#;

    let report = error(source);
    assert!(
        report.contains(
            "expected: `(a: Nat, b: Nat) -> /std/Eq(@/std/Ordering)(/std/ops/Ord/ord(a, b), Bytes/ord(Hash/hash(@_, use flat, a), Hash/hash(@_, use flat, b)))`"
        ),
        "{report}"
    );
}

// Two `use` premises that each hold the goal as a superclass, as near as the other, leave no tiebreak: the report names both premises as they are written, and no binder the compiler made for them. It points at the call, whether the goal is answered on the spot, its type written, or waits for the argument to give it.
#[test]
fn an_ambiguous_superclass_names_the_premises_it_is_reached_from() {
    for call in ["Show/show(x)", "Show/show(@T, x)"] {
        let report = error(&fill!(
            r#"
        use /std/{Str, Show}
        concept Pretty(T: Type): Type { use Show(T), }
        concept Loud(T: Type): Type { use Show(T), }
        pub def say(@T: Type, use Pretty(T), use Loud(T), x: T) -> Str => ${call};
        /std/print("")
        "#,
            call
        ));
        assert!(
            report.contains("ambiguous witness")
                && report.contains(
                    "two premises hold it as a superclass, neither nearer than the other\n│  they are `use Pretty(T)` and `use Loud(T)`"
                ),
            "{report}"
        );
        let caret = format!(" {}", "^".repeat(call.len()));
        assert!(
            report.lines().any(|line| line.trim_end().ends_with(&caret)),
            "{call}: {report}"
        );
    }
}

// One premise that holds the goal by two paths, reaching two applications written apart that are one by conversion: a scope is a structure of one field of type `{}`, so every two scopes are one by η. The report names what each path reaches, so a reader sees why two scopes leave no tiebreak.
#[test]
fn an_ambiguous_superclass_names_what_each_path_reaches() {
    let source = r#"
        use /std/{Nat}
        use /std/ops/{Monad}
        pub struct Scope: Type { unit: {} }
        pub struct Act(@s: Scope, A: Type): Type { run: A }
        pub def f(@s: Scope, @c: Scope, use Monad/Lift((B) => Act(@s, B), (B2) => Act(@c, B2)), x: Nat) -> Act(@c, Nat) =>
            Monad/pure(x);
        /std/print("")
        "#;

    let report = error(source);
    assert!(
        report.contains(
            "the paths reach `Monad((B) => Act(@s, B))` and `Monad((B2) => Act(@c, B2))`, which are one by conversion"
        ),
        "{report}"
    );
}
