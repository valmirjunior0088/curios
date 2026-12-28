//! Which of a declaration's levels its callers choose and where every other one lands: minimized rather than generalized, a witness's and a field's, a weak equation's, and one nothing holds.

use {
    crate::{test_support::*, tests::universes::test_support::*},
    curios_common::fill,
};

// A universe parameter is minted only from a declaration's *interface* — its type and the registry signatures a use site instantiates. A level reachable only through the body is minimized to a constant instead (`UniverseSolver::finalize`'s `internal` set, which no occurrence could choose a value for). So `carrier`'s one parameter is the level its result holds, `Box`'s own, which the family is invariant in and a caller may need higher, and the `Type` it stores is no second one; `holder` takes that one beside the level of its `Type`-sorted parameter.
//
// That is no bound on what a value carries. A parameter's own sort reaches a payload through an implicit argument, `lifted` storing `Type u` for its `S: Type u`, so its vector reads both of its levels held where `holder`'s reads its parameter's irrelevant, and two instances of `lifted` at one argument are two values: the pair [Case equations and their key](../../../../../documentation/design/soundness/case-equations-and-their-key.md) keeps a key's levels for.
//
// The counts are asserted rather than a printout matched, because the parameter count is the thing the argument turns on and a printer is free to render it differently.
#[test]
fn a_body_carried_level_is_minimized_rather_than_generalized() {
    let source = r#"
        use /std/{Nat, Str}
        induct Box : pub Type
        | wrap(Type)
        end
        induct Any : pub Type
        | any(@A: Type, a: A)
        end
        def carrier : Box = Box/wrap(Type);
        def holder(@A : Type) -> Box => Box/wrap(A);
        def lifted(S : Type) -> Any => Any/any(S);
        /std/print("both")
        "#;

    let parameters = universe_parameters(source);

    assert_eq!(
        parameters.get("/carrier"),
        Some(&1),
        "a body-carried level became a parameter a use site can choose, or the level its result holds stopped being one: {parameters:?}",
    );
    assert_eq!(
        parameters.get("/holder"),
        Some(&2),
        "an interface level stopped generalizing, so the control no longer separates the two: {parameters:?}",
    );

    let held = definition_variances(source);

    assert_eq!(
        held.get("/holder").map(String::as_str),
        Some("*="),
        "a value that stores its parameter came to hold that parameter's sort, or stopped holding its family's level: {held:?}",
    );
    assert_eq!(
        held.get("/lifted").map(String::as_str),
        Some("=="),
        "a value that stores its parameter's sort stopped holding it: {held:?}",
    );
}

// **A family's level is its callers' where a parameter is typed at it or an instance holds it, and no other is.** `Tree`'s payload names `List` over the family itself, at a level nothing but the family's own sort bounds. `List` is irrelevant in it, so no two instances of `Tree` would differ in it, and it is minimized where its group closes: `Tree` takes no level, and neither does a signature that names it. `Wrap` keeps the level its parameter is typed at, and `Kept` the one its field holds.
#[test]
fn a_family_takes_no_level_its_instances_cannot_differ_in() {
    let source = r#"
        use /std/{Str, List}
        pub induct Tree: pub Type | leaf(Str) | node(List(Tree)) end
        pub induct Wrap(A: Type): pub Type | wrap(a: A, rest: List(Wrap(A))) end
        pub struct Kept: pub Type { A: Type }
        pub def leaves(t: Tree) -> List(Tree) => [t];
        /std/print("sorted")
        "#;

    let parameters = universe_parameters(source);
    for (name, count) in [("/Tree", 0), ("/leaves", 0), ("/Wrap", 1), ("/Kept", 1)] {
        assert_eq!(
            parameters.get(name),
            Some(&count),
            "a family took a level no instance of it holds, or lost one that types a parameter or that an instance holds: {parameters:?}",
        );
    }
}

// **A field read through a definition holds what the field's value holds.** `small` and `large` are polymorphic in the level `Config`'s field is typed at, and so is each witness of `/std/ops/Div`, in the level of the proposition `Div` states. A projection of one of them unfolds to the field's value, which holds no level here — `Nat`, a `Type` at the least level, `Nat`'s own `div` — so each signature reading a field through them settles that level at its least value, `one` and `two` among them, where each written `/` was a parameter of its own. The definitions keep their level: their own types hold it.
#[test]
fn a_field_read_through_a_definition_holds_what_its_value_holds() {
    let source = r#"
        use /std/{Nat, Eq}
        struct Config: Type { t: Type }
        def small: Config = Config { t = Nat };
        def large: Config = Config { t = Type };
        def through_small(x: small.t) -> Nat => 0;
        def through_large(x: large.t) -> Nat => 0;
        def one(n: Nat) -> Eq()(n / 256, n / 256) => Eq/refl();
        def two(n: Nat, m: Nat) -> Eq()(n / 256 + m / 16, n / 256 + m / 16) => Eq/refl();
        /std/print("read")
        "#;

    let parameters = universe_parameters(source);
    for (name, count) in [
        ("/small", 1),
        ("/large", 1),
        ("/through_small", 0),
        ("/through_large", 0),
        ("/one", 0),
        ("/two", 0),
    ] {
        assert_eq!(
            parameters.get(name),
            Some(&count),
            "a signature kept a level only the literal it projects names, or a record-valued definition lost its own: {parameters:?}",
        );
    }
}

// **A definition whose value is a field of one of its binders holds what that field holds.** `get` is `c.t` beneath its binder, so `get(small)` is `small`'s field once `get` unfolds and holds no level, as `small.t` holds none above; a method named by its path, `Sized/Carrier(@Nat)`, is such a definition over its witness, and holds of it what the operator projecting the method holds. Read by the argument's own vector instead, each kept the level `small` and the witness are polymorphic in, which the definitions keep since their own types hold it.
#[test]
fn a_definition_that_forwards_a_field_holds_what_the_field_holds() {
    let source = r#"
        use /std/{Nat}
        struct Config: Type { t: Type }
        def small: Config = Config { t = Nat };
        def get(c: Config) -> Type => c.t;
        def through_get(x: get(small)) -> Nat => 0;
        concept Sized(T: Type): Type { Carrier: Type }
        satisfy Sized(Nat) { Carrier = Nat }
        def named(x: Sized/Carrier(@Nat)) -> Nat => 0;
        /std/print("read")
        "#;

    let parameters = universe_parameters(source);
    for (name, count) in [
        ("/small", 1),
        ("the witness in the entry module", 1),
        ("/through_get", 0),
        ("/named", 0),
    ] {
        assert_eq!(
            parameters.get(name),
            Some(&count),
            "a signature kept a level its forwarded field does not hold, or a definition lost its own: {parameters:?}",
        );
    }
}

// **A concept's method level is its family's domain.** `ret`'s `@A: Type` is bounded only by the domain of `M`, and cumulativity already lets a caller pass anything smaller, so it is that domain: `Mon` takes its family's domain and codomain and no parameter per method. Generalized apart, a method level is one an implementation may answer at below its family's domain, which would leave `Result`'s `Monad` witness taking `Type 0` payloads only. `Two` is the control: its `pick` is bounded by two families' domains, which name no one level to be, so it keeps a level of its own.
#[test]
fn a_method_level_bounded_by_one_domain_is_that_domain() {
    let source = r#"
        concept Mon(M: (Type) -> Type): pub Type {
            ret(@A: Type, A) -> M(A),
        }
        concept Two(M: (Type) -> Type, N: (Type) -> Type): pub Type {
            pick(@A: Type, M(A)) -> N(A),
        }
        /std/print("tied")
        "#;

    let parameters = universe_parameters(source);

    assert_eq!(
        parameters.get("/Mon"),
        Some(&2),
        "a method level bounded by its family's domain alone was generalized apart from it: {parameters:?}",
    );
    assert_eq!(
        parameters.get("/Two"),
        Some(&5),
        "a method level bounded by two domains was identified with one of them: {parameters:?}",
    );
}

// **A witness leaves its method levels to its callers.** `Mon`'s `ret` quantifies `@A: Type` bounded above by the domain of the family `M`, and that level is the family's domain (`a_method_level_bounded_by_one_domain_is_that_domain`), which the witness's `(A: Type) => Box(A)` leaves to its caller. At a level of its own, the witness's goal would name it only as an argument of its occurrence of `Mon`, where it counts as a result sort and goes to zero, so `ret` through the witness would take `Type 0` payloads only and refuse `Mon/ret(Nat)` at `Box(Type)` as a `Type` strictly below itself. `small` is the control: the same witness at a small payload.
#[test]
fn a_witness_leaves_its_method_levels_to_its_callers() {
    let source = r#"
        use /std/{Nat}
        concept Mon(M: (Type) -> Type): pub Type {
            ret(@A: Type, A) -> M(A),
        }
        induct Box(A: Type): pub Type
        | box(A)
        end
        satisfy Mon((A: Type) => Box(A)) {
            ret(@_, a) => Box/box(a),
        }
        def small: Box(Nat) = Mon/ret(3);
        def large: Box(Type) = Mon/ret(Nat);
        match large | box(_) => /std/print("large") end
        "#;

    assert_eq!(run(source), b"large");
}

// **An occurrence sits where its argument does.** `List(Nat)` checks `Nat : Type 0` against the level its occurrence of `List` mints, which records nothing a cabinet keeps; generalized as interface where it stands in a signature, that level would give `pair_of` a parameter per occurrence, each above the `Type 0` both checkers size the enclosing tuple and `Io` by — a tuple type is sized from its parts' reducts, where the occurrence is gone. `UniverseSolver::finalize` settles an occurrence's level at its recorded floor instead, which is its argument's level, so the written type sits where its reduct does. `Tree` holds a list of itself and settles the same way rather than generalizing the list's level above the family's own. `keep` is the control: its `A` is a binder a caller chooses, and the occurrence of `List` over it settles at `A`'s level, which stays the one parameter.
#[test]
fn an_occurrence_level_settles_at_its_argument_rather_than_generalizing() {
    let source = r#"
        use /std/{List, Nat, Io}
        induct Tree : pub Type
        | leaf(Nat)
        | node(List(Tree))
        end
        def pair_of(x: List(Nat)) -> Io({List(Nat), List(Nat)}) => Io/pure((x, x));
        def keep(@A: Type, x: List(A)) -> List(A) => x;
        /std/print("settled")
        "#;

    let parameters = universe_parameters(source);

    assert_eq!(
        parameters.get("/pair_of"),
        Some(&0),
        "an occurrence's level was generalized above its argument's: {parameters:?}",
    );
    assert_eq!(
        parameters.get("/Tree"),
        Some(&0),
        "a family's occurrence of a former over itself was generalized: {parameters:?}",
    );
    assert_eq!(
        parameters.get("/keep"),
        Some(&1),
        "a level a caller chooses stopped generalizing, so the control no longer separates the two: {parameters:?}",
    );
}

// **A declaration's levels do not follow where its witnesses are written.** `rewrap`'s `!` asks for `Monad(Box)`, and `same` reaches `Hash(Box(A))` through the `use` premise of a function another unit declares. A goal whose witness the unit declares and has not elaborated voids its item's attempt, which is made again once the witness has: so each goal resolves while its declaration's levels are open, `A` stays the caller's, and a use at `Type` is accepted with the witness written before the declaration or after it. Settled at its least levels instead, a declaration written before its witness would offer `A` at one level, and `big` would be refused.
#[test]
fn a_declarations_levels_do_not_follow_where_its_witnesses_are_written() {
    let through_bang = (
        "def rewrap(@A: Type, b: Box(A)) -> Box(A) => let a = b!; Box { value = a };",
        "satisfy Monad(Box) { pure(@_, a) => Box { value = a }, bind(@_, @_, m, f) => f(m.value) }",
        "def big: Box(Type) = rewrap(Box { value = Nat });",
        "/rewrap",
    );
    let through_a_premise = (
        "def same(@A: Type, b: Box(A)) -> Bytes => Hash/of(b);",
        "satisfy (@A: Type) -> Hash(Box(A)) { hash(_) => 0x[], }",
        "def big: Bytes = same(Box { value = Nat });",
        "/same",
    );
    let program = |first: &str, second: &str, use_: &str| {
        fill!(
            r#"
            use /std/{Bytes, Hash, Nat}
            use /std/ops/{Monad}
            pub struct Box(A: Type): pub Type { value: A }
            ${first}
            ${second}
            ${use_}
            /std/print("settled")
            "#,
            first,
            second,
            use_
        )
    };

    for (declaration, witnesses, use_, name) in [through_bang, through_a_premise] {
        let before = universe_parameters(&program(declaration, witnesses, use_));
        let after = universe_parameters(&program(witnesses, declaration, use_));

        assert_eq!(
            before.get(name),
            Some(&1),
            "a declaration written before its witness lost the level its caller chooses: {before:?}",
        );
        assert_eq!(
            before, after,
            "where a witness is written decided a declaration's levels"
        );
    }
}

// A level that occurs only in a declaration's result sort is one no use site can choose, and `finalize_definition` minimizes it rather than minting a parameter for it. The group path generalizes the same signatures, so the same rule must hold there: a `rec` returning a type, and a `rec` proof whose family level sits only in its result, take no more parameters than the `def` beside them. Without this a definition's scheme would depend on which path elaborated it — a fact no reader can see once a group is decided by whether a body names itself.
#[test]
fn a_rec_result_sort_level_is_minimized_like_a_let_s() {
    let source = r#"
        use /std/{Nat, Eq}
        induct N : pub Type | z() | s(N) end
        def f(n: N) -> Type => N;
        def g(n: N) -> Type =>
            match n
            | z() => N
            | s(m) => g(m)
            end;
        def count(n: N) -> Nat =>
            match n
            | z() => 0
            | s(m) => count(m) + 1
            end;
        def count_self(n: N) -> Eq()(count(n), count(n)) =>
            match n
            | z() => Eq/refl()
            | s(m) => Eq/refl()
            end;
        /std/print("same")
        "#;

    let parameters = universe_parameters(source);

    assert_eq!(
        parameters.get("/f"),
        Some(&0),
        "the let's result-sort level became a parameter: {parameters:?}",
    );
    assert_eq!(
        parameters.get("/g"),
        Some(&0),
        "the rec's result-sort level was generalized where the let's was minimized: {parameters:?}",
    );
    assert_eq!(
        parameters.get("/count_self"),
        Some(&0),
        "the recursive proof's family level was generalized: {parameters:?}",
    );
}

// **A level a signature holds where conversion compares it stays its caller's, whatever its body bounds it by.** `Value` carries a type and is invariant in its level, so `v`'s is the declaration's parameter. `all` has both a local definition over `Value` and a `Monad` witness resolved in its body: the witness requires the error type's level to be at most the payload's, which leaves the payload's level a lower bound, and an occurrence nothing holds follows such a bound down, as `Io(List(Str))` follows its payload to zero. A level held by its position does not: the bound is the declaration's constraint. `one` and `plain`, each with one of the two, are the controls.
#[test]
fn a_level_a_signature_holds_stays_its_callers_through_a_bound_from_the_body() {
    let source = r#"
        use /std/{Str, List, Result}
        pub struct Value: pub Type { A: Type, read: (Str) -> Result(Str, A) }
        def all(v: Value, xs: List(Str)) -> Result(Str, List(v.A)) =>
            let read_with(w: Value, s: Str) -> Result(Str, w.A) =>
                Result/map_failure(w.read(s), (reason) => Str/concat("bad: ", reason));
            List/traverse(xs, (s) => read_with(v, s));
        def one(v: Value, xs: List(Str)) -> Result(Str, List(v.A)) =>
            let read_with(w: Value, s: Str) -> Result(Str, w.A) =>
                Result/map_failure(w.read(s), (reason) => Str/concat("bad: ", reason));
            match xs
            | [] => Result/success([])
            | [s, .._] => Result/map(read_with(v, s), (a) => [a])
            end;
        def plain(v: Value, xs: List(Str)) -> Result(Str, List(v.A)) =>
            List/traverse(xs, (s) => v.read(s));
        /std/print("settled")
        "#;

    let parameters = universe_parameters(source);

    for name in ["/all", "/one", "/plain"] {
        assert_eq!(parameters.get(name), Some(&1), "{name}: {parameters:?}");
    }
}

// **A type-valued definition's body level is its callers' where its body holds it.** `Holder`'s body names `Value` at an occurrence of its own, which nothing in the source ties to its parameter's. `Value` is invariant in its level, so an occurrence of `Holder` unfolds to a record that holds it, and it is `Holder`'s second parameter; `hold` builds that record from its argument, where the two are one level, and takes a `Value` whose `A` is `Type`. `Types` keeps the level of the `Type` it lists, and the recursive `Tower` those of its two occurrences of `Value`, `top` following it.
#[test]
fn a_type_valued_definitions_body_level_is_its_callers() {
    let program = |use_: &str| {
        fill!(
            r#"
            use /std/{Str, Nat, List, Result}
            pub struct Value: pub Type { A: Type, read: (Str) -> Result(Str, A) }
            pub def Holder(v: Value) -> Type => {held: Value, tag: Nat};
            pub def hold(v: Value) -> Holder(v) => (held = v, tag = 0);
            pub def Types: Type = List(Type);
            pub def Tower(n: Nat) -> Type => match n | 0 => Value | k + 1 => {head: Value, rest: Tower(k)} end;
            pub def top(v: Value) -> Tower(0) => v;
            ${use_}
            /std/print("held")
            "#,
            use_
        )
    };

    let parameters = universe_parameters(&program(""));
    for (name, count) in [
        ("/Holder", 2),
        ("/hold", 1),
        ("/Types", 1),
        ("/Tower", 2),
        ("/top", 2),
    ] {
        assert_eq!(
            parameters.get(name),
            Some(&count),
            "a level a type-valued definition's body holds stopped being its callers', or one it does not hold became theirs: {parameters:?}",
        );
    }

    let large = r#"def large: Value = Value { A = Type, read = (_) => Result/success(Nat) };
        pub def held: Holder(large) = hold(large);"#;
    assert_eq!(typecheck(&program(large)), Ok(()));
}

// **A definition typed by a name or a call that comes to `Type` answers a type.** An abbreviation of `Type`, a function answering a function type into it, a computed `Type` and a sibling's call, at once or a step of its recursion in, each leave `Holder` the level its body holds, as `Type` written out does. A level its value drops is irrelevant either way.
#[test]
fn a_definition_whose_type_reduces_to_a_sort_answers_a_type() {
    for (declared, held) in [
        ("pub def Holder: Type = {held: Value, tag: Nat};", "Holder"),
        (
            "pub def Kind: Type = Type;
            pub def Holder: Kind = {held: Value, tag: Nat};",
            "Holder",
        ),
        (
            "pub def Family(A: Type) -> Type => (A) -> Type;
            pub def Holder: Family(Nat) = (_) => {held: Value, tag: Nat};",
            "Holder(0)",
        ),
        (
            "pub def Tower(n: Nat) -> Type => match n | 0 => Type | m + 1 => Tower(m) end;
            pub def Holder: Tower(1) = {held: Value, tag: Nat};",
            "Holder",
        ),
        (
            "pub def K(n: Nat) -> Type => match n | 0 => Type | m + 1 => Holder end;
            pub def Holder: K(0) = {held: Value, tag: Nat};",
            "Holder",
        ),
        (
            "pub def K(n: Nat) -> Type =>
                match n
                | 0 => Type
                | m + 1 => match m == 7 | true => Holder | false => K(m) end
                end;
            pub def Holder: K(1) = {held: Value, tag: Nat};",
            "Holder",
        ),
    ] {
        let program = fill!(
            r#"
            use /std/{Nat}
            pub struct Value: pub Type { A: Type }
            pub def large: Value = Value { A = Type };
            ${declared}
            pub def held: ${held} = (held = large, tag = 0);
            /std/print("held")
            "#,
            declared,
            held
        );
        assert_eq!(typecheck(&program), Ok(()), "{declared}");
    }

    for answered in ["Type", "Kind"] {
        let vectors = definition_variances(&fill!(
            r#"
            use /std/{Nat}
            pub def Kind: Type = Type;
            pub def Ignoring(A: Type) -> Type => Nat;
            pub def Dropped(A: Type) -> ${answered} => Ignoring(A);
            /std/print("dropped")
            "#,
            answered
        ));
        assert!(
            vectors
                .get("/Dropped")
                .is_some_and(|vector| !vector.contains('=')),
            "a level a definition's value drops is held where it answers `{answered}`: {vectors:?}",
        );
    }
}

// **A definition is applied in full by what its type comes to.** Two uses of `same` stand in one type at two levels its value holds none of, and are one term there whether its type is the arrow, a name for it or a call that comes to it, and whether its body is a function or the name of one. A proof that two types are one is refused where they are two.
#[test]
fn a_definition_typed_by_a_name_for_a_function_type_is_applied_as_the_arrow_is() {
    let program = |declared: &str, used: &str, answer: &str| {
        fill!(
            r#"
            use /std/{Nat, Eq}
            pub struct At(A: Type, a: A): pub Type { b: A }
            pub def Family: Type = (Type) -> Type;
            pub def Reach(n: Nat) -> Type => match n | 0 => (Type) -> Type | _ + 1 => Nat end;
            pub def id(A: Type) -> Type => A;
            pub def through(F: (Type) -> Type, T: Type, y: F(At(Type, T)), p: Eq()(T, F(Nat))) -> Nat => 0;
            ${declared}
            pub def used: Nat = through(${used}, ${used}(Nat), At { b = Nat }, ${answer});
            /std/print("used")
            "#,
            declared,
            used,
            answer
        )
    };

    for declared in [
        "pub def same: (Type) -> Type = (A) => A;",
        "pub def same: Family = (A) => A;",
        "pub def same: Reach(0) = (A) => A;",
        "pub def same: Family = id;",
    ] {
        assert_eq!(
            typecheck(&program(declared, "same", "Eq/refl()")),
            Ok(()),
            "{declared}"
        );
        let vectors = definition_variances(&program(declared, "same", "Eq/refl()"));
        assert!(
            vectors
                .get("/same")
                .is_some_and(|vector| !vector.is_empty() && !vector.contains('=')),
            "{declared}: {vectors:?}"
        );
    }

    // The proof is of the two uses' values, and `Nat` is not what `next` answers of it.
    let next = "pub def next: Family = (A) => {A, Nat};
        pub def refused(p: (T: Type, Eq()(T, next(Nat))) -> Nat) -> Nat => p(Nat, Eq/refl());";
    let refusal = typecheck(&program(next, "id", "Eq/refl()")).unwrap_err();
    assert!(
        refusal.contains("`Nat` and `{Nat, Nat}` differ"),
        "{refusal}"
    );
}

// **A recursion and a function that answers a record are counted alike.** Each is declared at a name for its function type, and holds none of its levels there, as at the arrow written out.
#[test]
fn a_recursion_and_a_record_typed_by_a_name_hold_no_level_the_arrow_does_not() {
    let program = |member: &str, record: &str| {
        fill!(
            r#"
            use /std/{Nat}
            pub def Member: Type = (Nat, Type) -> Nat;
            pub def Record: Type = (Type) -> {Nat, Nat};
            pub def down: ${member} = (n, A) => match n | 0 => 0 | k + 1 => down(k, A) end;
            pub def pair: ${record} = (A) => (0, 1);
            /std/print("filed")
            "#,
            member,
            record
        )
    };

    let named = definition_variances(&program("Member", "Record"));
    let written = definition_variances(&program("(Nat, Type) -> Nat", "(Type) -> {Nat, Nat}"));
    for name in ["/down", "/pair"] {
        for vectors in [&named, &written] {
            assert!(
                vectors
                    .get(name)
                    .is_some_and(|vector| !vector.is_empty() && !vector.contains('=')),
                "{name}: {vectors:?}"
            );
        }
    }
}

// **The library's instances.** `/std/Cli` describes and parses a declaration at any level: `help` prints one whose reader answers a type, and `parse` walks it. The stock readers keep their level, a `Value` being invariant in it, so a declaration holds `nat` beside a reader of a type.
#[test]
fn the_command_line_parser_takes_a_spec_at_any_universe_instance() {
    let program = |body: &str| {
        fill!(
            r#"
            use /std/{Cli, Str, Nat, List, Result, Option, Map}
            use /std/Cli/{Value, Field, reader, option, nat, parse, help}
            def large: Value = reader(@Type, "T", (_) => Result/success(Nat), (_) => "a type");
            def spec: List(Field) = [option("t", large, "a type")];
            def cli: Cli = Cli/of(Cli/leaf("probe", "a probe", spec, Cli/positionals([])), Option/none());
            ${body}
            "#,
            body
        )
    };

    let described = program(r#"/std/print(help(cli, ["probe"]))"#);
    let printed = String::from_utf8(run(&described)).expect("help prints text");
    assert!(printed.contains("--t <T>"), "got: {printed}");

    let mixed = program(
        r#"pub def mixed: List(Field) = [option("n", nat, "a number"), option("t", large, "a type")];
        /std/print("mixed")"#,
    );
    assert_eq!(typecheck(&mixed), Ok(()));

    let parsed = program(
        r#"pub def parsed: Cli/Reading(Cli/Parsed(cli.command)) = parse(cli, [], Map/empty());
        /std/print("parsed")"#,
    );
    assert_eq!(typecheck(&parsed), Ok(()));
}

// **A weak equation decides no level a signature holds.** Two instances of a family meet at a position it is irrelevant in wherever a small action is sequenced into a larger region or an arm answers at an instance of its own, and the pair is joined where the declaration closes. Joined to a level the signature holds, it would decide that level for every caller. `both`'s arms each answer at their own constructor's level: joined through the declared result they make `Kind`'s two levels one, which a caller holding a `Kind` at two cannot pass. `counted`'s region is a `State` at its payload's level and the action it sequences sits at zero: the two joined hold `A` to zero, and `counted` at a type is refused. Each such pair is dropped, and the occurrence it would have joined settles from its own bounds.
#[test]
fn a_weak_equation_decides_no_level_a_signature_holds() {
    let arms = r#"
        use /std/{Str, Result}
        pub struct Value: pub Type { A: Type, read: (Str) -> Result(Str, A) }
        pub induct Kind: pub Type
        | one(v: Value)
        | two(v: Value)
        end
        def Carrier(k: Kind) -> Type => match k | one(v) => v.A | two(v) => v.A end;
        def read_hoisted(v: Value, s: Str) -> Result(Str, v.A) => v.read(s);
        pub def both(k: Kind, s: Str) -> Result(Str, Carrier(k)) =>
            match k
            | one(v) => read_hoisted(v, s)
            | two(v) => read_hoisted(v, s)
            end;
        /std/print("arms")
        "#;
    let parameters = universe_parameters(arms);
    assert_eq!(parameters.get("/both"), Some(&2), "{parameters:?}");

    let region = r#"
        use /std/{Nat, State}
        def tick: State(Nat, {}) = State/update((n) => n + 1);
        pub def counted(@A: Type, a: A) -> State(Nat, A) =>
            let _ = tick!;
            State/pure(a);
        pub def at_type: State(Nat, Type) = counted(Nat);
        /std/print("region")
        "#;
    assert_eq!(typecheck(region), Ok(()));
    let parameters = universe_parameters(region);
    assert_eq!(parameters.get("/counted"), Some(&1), "{parameters:?}");
}

// **A level nothing holds settles at its least value.** An occurrence's level that stands only where conversion compares nothing is no caller's to choose. `parameters` answers an `Option` of a record through a local definition answering the same, each `Option`'s level bounded by the other's alone, and the witness of `Source` over `Io` names a bare `Io` at a level nothing bounds from below. Each settles at zero, and no parameter is carried for it. Nothing reads such a level, so a region at a larger one is still sequenced through the witness.
#[test]
fn a_level_nothing_holds_settles_at_its_least_value() {
    let source = r#"
        use /std/{Nat, Io, List, Option}
        use /std/ops/{Monad}
        pub concept Source(M: (Type) -> Type, S: Type): pub Type {
            pull(s: S) -> M(Nat),
        }
        satisfy Source(Io, Nat) {
            pull(n) => Io/pure(n),
        }
        pub def drained(@M: (Type) -> Type, @S: Type, use Monad(M), use Source(M, S), s: S) -> M(Nat) =>
            Source/pull(s);
        pub def large() -> Io(Type) =>
            let _n = drained(3)!;
            Io/pure(Nat);
        def parameters_from(j: Nat) -> Option({nums: List(Nat), final: Nat}) =>
            match j
            | 0 => Option/none()
            | m + 1 => parameters_from(m)
            end;
        pub def parameters(n: Nat) -> Option({nums: List(Nat), final: Nat}) =>
            parameters_from(n);
        /std/print("least")
        "#;

    let parameters = universe_parameters(source);
    for name in ["/parameters", "the witness in the entry module"] {
        assert_eq!(parameters.get(name), Some(&0), "{name}: {parameters:?}");
    }
    assert_eq!(run(source), b"least");
}

// **A declaration under two premises over one carrier is judged alike by both checkers.** `both` builds a `Map` under its `Hash/Key(K)` premise and sorts the map's keys under its `Ord(K)` one, each premise a witness with levels of its own over the one `K`.
#[test]
fn a_declaration_under_a_key_and_an_order_over_one_carrier_is_judged_alike() {
    let source = r#"
        use /std/{Nat, List, Map, Hash} use /std/ops/{Ord}
        pub def both(@K: Type, use Hash/Key(K), use Ord(K), use Ord/Lawful(K), keys: List(K)) -> List(K) =>
            let m: Map(K, Nat) = Map/of_list(List/map(keys, (k: K) => (k, 0)));
            List/sort(Map/keys(m));
        /std/print("both")
        "#;

    assert_eq!(run(source), b"both");
}

// A constructor applied in full is a value of its family, which `Option` compares at no level: two of them in a signature hold none, where each would otherwise be a parameter no caller can choose anything by, and one the declaration's closing reads against every other. A family whose constructor holds a type keeps its level.
#[test]
fn a_constructor_in_a_signature_holds_no_level_its_family_does_not() {
    let source = r#"
        use /std/{Nat, Option, Eq}
        induct Any: pub Type | any(A: Type, a: A) end
        def none(o: (Nat) -> Option(Nat), h: Eq()(o(0), Option/none()), k: Eq()(o(1), Option/none())) -> Nat => 1;
        def some(o: (Nat) -> Option(Nat), h: Eq()(o(0), Option/some(1)), k: Eq()(o(1), Option/some(2))) -> Nat => 1;
        def held(a: Any, h: Eq()(a, Any/any(Nat, 1))) -> Nat => 1;
        /std/print("")
        "#;

    let parameters = universe_parameters(source);
    assert_eq!(parameters.get("/none"), Some(&0), "{parameters:?}");
    assert_eq!(parameters.get("/some"), Some(&0), "{parameters:?}");
    assert_eq!(parameters.get("/held"), Some(&1), "{parameters:?}");
}
