//! Eta at a function, a record and a struct: an expansion that drops a binder or swaps components is none, a literal's eta where no type directs it, a struct's function fields, a struct eta would not end at, refused where it is declared, through a recursion too, two neutrals at a judged struct, projected as two at a record are, and the chains an arm holds where no position gives its body a type.

use {super::test_support::*, crate::test_support::*, curios_common::fill, curios_elab::Error};

// Eta and untyped child positions. Conversion is type-directed, so eta is what converts `f` with `(x) => f(x)` and `p` with `(p.0, p.1)` without either side having to be written in that shape. Both rules are *accepting*, so each widens what counts as equal, and the two refusals beside them are what keep the acceptance from reading as "any two functions convert" and "any two records convert": drop the binder from the expansion and the equation dies, swap the components and it dies. Without them a `compare` that answered `true` at every Π and every Σ would satisfy the accepting rung and nothing here would notice.
#[test]
fn converts_a_function_and_a_record_with_their_expansions() {
    assert_eq!(
        run(ETA_CONVERTS_A_FUNCTION_AND_A_RECORD_WITH_THEIR_EXPANSIONS),
        b"1"
    );
}

// The control is the expansion that keeps its binder.
#[test]
fn an_expansion_that_drops_its_binder_is_not_eta() {
    control(
        r#"
        use /std/{Eq, Nat}

        def dropped(g : (Nat) -> Nat) -> Eq()((x : Nat) => g(x), g) => Eq/refl();

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[("(x : Nat) => g(x)", "(x : Nat) => g(0)")])
    .by_elaborator_in("/dropped", |error| {
        matches!(error, Error::TypeMismatch { .. })
    });
}

// The control is the expansion in order.
#[test]
fn an_expansion_that_swaps_its_components_is_not_eta() {
    control(
        r#"
        use /std/{Eq, Nat}

        def swapped(p : {Nat, Nat}) -> Eq()((p.0, p.1), p) => Eq/refl();

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[("(p.0, p.1)", "(p.1, p.0)")])
    .by_elaborator_in("/swapped", |error| {
        matches!(error, Error::TypeMismatch { .. })
    });
}

// **Eta by a literal holds where no position gives a type.** A stuck elimination's arm, a lambda's body inside one, and — with no `match` written — the arms a definition unfolds to once a record's eta has projected its two calls are compared with no type, so a lambda or a tuple literal there is compared with its neutral at the type a lookup gives the neutral. Without that an expansion equal to its neutral at a goal is refused where no type directs it, and conversion is no congruence.
//
// The two refusals beside it are the near misses of the first fixtures, in the same position: the rule compares what the literal holds, and does not give up on functions and records there.
#[test]
fn a_literals_eta_holds_where_no_type_directs_it() {
    assert_eq!(run(A_LITERALS_ETA_HOLDS_WHERE_NO_TYPE_DIRECTS_IT), b"1");
}

// The control is the expansion that keeps its binder.
#[test]
fn an_expansion_that_drops_its_binder_is_not_eta_in_an_arm() {
    control(
        r#"
        use /std/{Eq, Nat, Bool}

        def dropped(b : Bool, g : (Nat) -> Nat)
            -> Eq()(match b | true => (x : Nat) => g(x + 0) | false => g end,
                    match b | true => g | false => g end)
            => Eq/refl();

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[("(x : Nat) => g(x + 0)", "(x : Nat) => g(0)")])
    .by_elaborator_in("/dropped", |error| {
        matches!(error, Error::TypeMismatch { .. })
    });
}

// The control is the expansion in order.
#[test]
fn an_expansion_that_swaps_its_components_is_not_eta_in_an_arm() {
    control(
        r#"
        use /std/{Eq, Nat, Bool}

        def swapped(b : Bool, p : {Nat, Nat})
            -> Eq()(match b | true => (p.0, p.1) | false => p end,
                    match b | true => p | false => p end)
            => Eq/refl();

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[("(p.0, p.1)", "(p.1, p.0)")])
    .by_elaborator_in("/swapped", |error| {
        matches!(error, Error::TypeMismatch { .. })
    });
}

// **A literal's eta is taken against every neutral, one set in both checkers.** A lookup types a stuck elimination as it types a variable, so a literal converges with the one it expands: a tuple literal and a lambda in a stuck elimination's arm, where no position gives a type, a tuple literal there against a definition that unfolds to one, and a struct literal at the struct's own type. Taken against a narrower set by one checker, a literal there elaborates and is refused by the certifier alone.
//
// The two refusals beside it are the near misses: the rule compares what the literal holds.
#[test]
fn a_literals_eta_is_taken_against_a_stuck_elimination() {
    assert_eq!(
        run(A_LITERALS_ETA_IS_TAKEN_AGAINST_A_STUCK_ELIMINATION),
        b"1"
    );
}

// The control is the literal in order.
#[test]
fn a_tuple_that_swaps_a_stuck_eliminations_components_is_not_its_eta() {
    control(
        r#"
        use /std/{Eq, Nat, Bool}

        def apart(b : Bool, c : Bool, p : {Nat, Nat}, q : {Nat, Nat})
            -> Eq(@({Nat, Nat}))(
                match b
                | true => ((match c | true => p | false => q end).0,
                           (match c | true => p | false => q end).1)
                | false => p
                end,
                match b
                | true => match c | true => p | false => q end
                | false => p
                end)
            => Eq/refl();

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[("q end).0,", "q end).1,"), ("q end).1)", "q end).0)")])
    .by_elaborator_in("/apart", |error| {
        matches!(error, Error::TypeMismatch { .. })
    });
}

// The control is the literal in order.
#[test]
fn a_struct_that_swaps_a_stuck_eliminations_fields_is_not_its_eta() {
    control(
        r#"
        use /std/{Eq, Nat, Bool}

        struct Record: pub Type { a: Nat, b: Nat }

        def apart(c : Bool, s : Record, r : Record)
            -> Eq(@(Record))(
                Record { a = (match c | true => s | false => r end).a,
                         b = (match c | true => s | false => r end).b },
                match c | true => s | false => r end)
            => Eq/refl();

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[("r end).a,", "r end).b,"), ("r end).b }", "r end).a }")])
    .by_elaborator_in("/apart", |error| {
        matches!(error, Error::TypeMismatch { .. })
    });
}

// **What this pins is the walk that compares nothing, and the invariant that licenses it.** Every field of `Sealed` is a proposition, so eta at the struct compares *nothing at all* and answers `true`. That is sound because `b` inhabits `Sealed` — conversion is only ever asked about two terms of one type — and because eta for a single-constructor record equates any inhabitant with the literal of its projections.
//
// Its comparison is `Sealed { one = p, two = q }` against `b` as arguments of `f`, and a spine's arguments take the telescope their head carries, so the goal states the type, and the walk stands on it rather than on either side's shape.
#[test]
fn a_nominal_structs_eta_is_not_forfeited_there() {
    assert_eq!(run(A_NOMINAL_STRUCTS_ETA_IS_NOT_FORFEITED_THERE), b"1");
}

// **`/std`'s own laws need the rest of it.** `State`'s left identity sets `State/bind`'s literal against the neutral `f(a)`, and two things make it converge. The field compares at the function type the declaration gives it, where eta opens both sides at a fresh state, rather than with no type. And a stuck *application* is projected as a variable is, where an eta taking only a variable or a projection would refuse the law not on its content but on the shape of the side it is stated against.
#[test]
fn a_structs_function_field_meets_a_neutral_application() {
    assert_eq!(
        run(A_STRUCTS_FUNCTION_FIELD_MEETS_A_NEUTRAL_APPLICATION),
        b"1"
    );
}

// The right identity is the same law with a variable on the neutral side — so this one needs the typed field alone, and it is what separates the two halves.
#[test]
fn a_structs_function_field_meets_a_neutral_variable() {
    assert_eq!(run(A_STRUCTS_FUNCTION_FIELD_MEETS_A_NEUTRAL_VARIABLE), b"1");
}

// The control for the pair above. Associativity sets two literals against each other, so both checkers compare the field at the declaration's telescope and the law certifies: what the two refusals lack is a typed position, not a rule about `State`.
#[test]
fn two_struct_literals_compare_their_function_fields() {
    assert_eq!(run(TWO_STRUCT_LITERALS_COMPARE_THEIR_FUNCTION_FIELDS), b"1");
}

// Two recursions of one shape that part in their base case. Unfolded once, each poses the same two calls again, and a conversion that took a pair it met again as held would equate two definitions that differ. The control's two recursions share their base case too, and convert.
#[test]
fn two_distinct_recursions_do_not_convert() {
    control(
        r#"
        use /std/{Nat, Eq}
        def f(n : Nat) -> Nat =>
            match n
            | 0 => 0
            | k + 1 => f(k)
            end;
        def g(n : Nat) -> Nat =>
            match n
            | 0 => 0
            | k + 1 => g(k)
            end;
        def same : Eq()(f, g) = Eq/refl();
        /std/print(Nat/to_str(f(3) + g(3)))
        "#,
        b"0",
    )
    .refused(&[(
        "| 0 => 0\n            | k + 1 => g(k)",
        "| 0 => 1\n            | k + 1 => g(k)",
    )])
    .by_elaborator_in("/same", |error| matches!(error, Error::TypeMismatch { .. }));
}

// **A hidden member is a slot of the value, and a literal's eta reads it.** `S`'s one relevant field, `k`, is hidden and its plain field is a unit, so an eta that walked only what an author writes would hold `S { @k = 0, u = () }` one with every `S`, and `cast` would carry `F` at `S { @k = 1, u = () }`, which is `True`, to `F` at `@k = 0`, which is `False`. The control is the literal that states the neutral's own `k`, which is its eta. `curios-cert`'s `recheck::shape_tests` puts the route to the certifier under this name.
#[test]
fn a_hidden_field_keeps_a_struct_literal_apart_from_a_neutral() {
    control(
        r#"
        use /std/{Nat}
        use /std/Bool/{Holds, True, False}

        struct S: pub Type { @k: Nat, u: {} }

        def F(t: S) -> Prop => Holds(match t.k | 1 => true | _ => false end);

        def cast(s: S, G: (S) -> Prop, y: G(s)) -> G(S { @k = s.k, u = () }) => y;

        def _held: F(S { @k = 1, u = () }) = cast(S { @k = 1, u = () }, F, True/qed());

        /std/print("1")
        "#,
        b"1",
    )
    .refused(&[
        ("G(S { @k = s.k, u = () })", "G(S { @k = 0, u = () })"),
        ("def _held: F(S { @k = 1, u = () })", "def _forged: False"),
    ])
    .by_elaborator_in("/cast", |error| matches!(error, Error::TypeMismatch { .. }));
}

// **A record eta would not end at is refused where it is declared.** Eta by the goal's type applies a function and projects a record, so two neutrals at a structure that reaches itself through a function's result pose their goal again without end: `Stream`'s `tail()` is a `Stream` again, and so is `L`'s, through the result `Lazy` holds its parameter at. Each is refused as a structure holding itself through its fields alone is. The control holds itself through a family beneath each result, where conversion compares two neutrals by their heads, and `Acc`, a proposition, holds itself through a result, which no eta is asked at; each stands. `curios-cert`'s `recheck::positivity_tests` puts the same records to the certifier under this name.
#[test]
fn a_record_holding_itself_through_a_functions_result_is_refused() {
    let control = control(
        r#"
        use /std/{Nat, Option}

        struct Lazy(A: Type): Type { get: () -> A }

        struct Stream: Type { head: Nat, tail: () -> Option(Stream) }

        struct L: Type { lazy: Lazy(Option(L)) }

        struct Acc(n: Nat): Prop { step: (m: Nat) -> Acc(m) }

        /std/print("ok")
        "#,
        b"ok",
    );
    for (from, to, at) in [
        (
            "tail: () -> Option(Stream)",
            "tail: () -> Stream",
            "/Stream",
        ),
        ("lazy: Lazy(Option(L))", "lazy: Lazy(L)", "/L"),
        (
            "struct Acc(n: Nat): Prop",
            "struct Acc(n: Nat): Type",
            "/Acc",
        ),
    ] {
        control
            .refused(&[(from, to)])
            .by_elaborator_in(at, |error| matches!(error, Error::HoldsItself { .. }));
    }
}

// **A record that holds itself through a recursive function of types is refused where it is declared.** `Wind(n, S(n))` is stuck on `n`, and at nought it answers what its first arm does: `S(0)` itself where that arm answers its argument, so `S(0)`'s field is an `S(0)`, a record no finite value has. The walk reads the stuck call by what the function's body holds of its parameters, found over its unfolding: an argument it answers at a field-only position continues the path, and one it wraps in a family does not.
#[test]
fn a_record_holding_itself_through_a_recursive_function_of_types_is_refused() {
    // A function that answers none of its arguments holds nothing, whatever it builds of itself: a `Tup(n)` holds a number and a shorter `Tup`, and no `Vect`.
    control(
        r#"
        use /std/{Nat}

        def Tup(n: Nat) -> Type =>
            match n
            | 0 => {}
            | k + 1 => {Nat, Tup(k)}
            end;

        struct Vect: Type { n: Nat, items: Tup(n) }

        /std/print("ok")
        "#,
        b"ok",
    );

    let control = control(
        r#"
        use /std/{Nat, List}

        def Wind(n: Nat, X: Type) -> Type =>
            match n
            | 0 => List(X)
            | k + 1 => Wind(k, X)
            end;

        struct S(n: Nat): Type { next: Wind(n, S(n)) }

        /std/print("ok")
        "#,
        b"ok",
    );
    for answered in ["X", "{X, Nat}"] {
        control
            .refused(&[("| 0 => List(X)", &format!("| 0 => {answered}"))])
            .by_elaborator_in("/S", |error| matches!(error, Error::HoldsItself { .. }));
    }
}

// **A record over a row that goes on at one less is judged by the row's own body.** The row calls itself at the successor a nested match opened, so each unfolding uncovers it again at a fresh number: met inside itself, it is read by what its body holds and unfolded no more. A row of the record itself is refused still.
#[test]
fn a_record_over_a_row_that_goes_on_at_a_nested_successor_is_judged_by_the_rows_body() {
    control(
        r#"
        use /std/{Nat}

        def Row(X: Type, n: Nat) -> Type =>
            match n
            | 0 => {}
            | j + 1 => {X, match j | 0 => {} | m + 1 => Row(X, m + 1) end}
            end;

        struct Table(X: Type): Type { n: Nat, cells: Row(X, n) }

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[("cells: Row(X, n)", "cells: Row(Table(X), n)")])
    .by_elaborator_in("/Table", |error| matches!(error, Error::HoldsItself { .. }));
}

// **So is one over a row that goes on at one less and names nothing its arm opened.** Each turn is a pair whatever the number is, and calls the row at `n - 1` in the arm past `0`: what keeps the walk from climbing is that an arm was opened, and not what the call names.
#[test]
fn a_record_over_a_row_whose_arm_names_nothing_is_judged_by_the_rows_body() {
    control(
        r#"
        use /std/{Nat}

        def Row(X: Type, n: Nat) -> Type => {X, match n | 0 => {} | _ => Row(X, n - 1) end};

        struct Table(X: Type): Type { n: Nat, cells: Row(X, n) }

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[("cells: Row(X, n)", "cells: Row(Table(X), n)")])
    .by_elaborator_in("/Table", |error| matches!(error, Error::HoldsItself { .. }));
}

// **A row that computes is what it comes to.** `Turn` hands its two types on the other way round at each turn, so its body holds both, and at a written number it holds the one its last turn answers: `Nat` at `2`, and the record at `1`. At a number nothing says, it is read by its body.
#[test]
fn a_record_over_a_row_at_a_written_number_is_judged_by_what_the_row_comes_to() {
    let program = control(
        r#"
        use /std/{Nat}

        def Turn(A: Type, B: Type, n: Nat) -> Type =>
            match n | 0 => A | j + 1 => {Nat, Turn(B, A, j)} end;

        struct S(n: Nat): Type { x: Turn(Nat, S(n), 2) }

        /std/print("ok")
        "#,
        b"ok",
    );

    for held in ["S(n), 1)", "S(n), n)"] {
        program
            .refused(&[("S(n), 2)", held)])
            .by_elaborator_in("/S", |error| matches!(error, Error::HoldsItself { .. }));
    }
}

// **What a call met inside itself does with an argument beyond holding it is the strict walk's to refuse.** The walk above reads such a call by which parameters its body holds, and a parameter the body applies or takes apart is none of them, so it finds no record there: a function applied at the row's second turn, and a type inside the value a type is computed from. The strict walk meets the call there or a turn before, and reads its arguments by what every turn does with them, at both polarities here, so the record is refused as not strictly positive, and never reaches the other.
//
// The row stands at a successor of a variable, where its second turn is under a match that waits. At a numeral every turn computes, no call is met, and the record stands among the fields, held by itself.
#[test]
fn a_record_a_met_call_applies_or_takes_apart_is_refused_as_not_strictly_positive() {
    let rows = control(
        r#"
        use /std/{Nat}

        def Row(F: (Nat) -> Type, G: (Nat) -> Type, n: Nat) -> Type =>
            match n
            | 0 => {}
            | j + 1 => {F(j), match j | 0 => {} | m + 1 => Row(G, F, m + 1) end}
            end;

        struct S(n: Nat): Type { cells: Row((_) => Nat, (_) => Nat, n + 1) }

        /std/print("ok")
        "#,
        b"ok",
    );
    rows.refused(&[("(_) => Nat, n + 1", "(_) => S(n), n + 1")])
        .by_elaborator_in("/S", |error| {
            matches!(error, Error::NotStrictlyPositive { .. })
        });
    rows.refused(&[("(_) => Nat, n + 1", "(_) => S(n), 3")])
        .by_elaborator_in("/S", |error| matches!(error, Error::HoldsItself { .. }));

    control(
        r#"
        use /std/{Nat}

        induct Code: Type
        | ty(T: Type)
        | pair(a: Code, b: Code)
        end

        def El(c: Code) -> Type => match c | ty(T) => T | pair(a, b) => {El(a), El(b)} end;

        struct S: Type { x: El(Code/pair(Code/ty(Nat), Code/ty(Nat))) }

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[("Code/pair(Code/ty(Nat)", "Code/pair(Code/ty(S)")])
    .by_elaborator_in("/S", |error| {
        matches!(error, Error::NotStrictlyPositive { .. })
    });
}

// **A record that holds itself through a match beside a recursion's call is refused where it is declared.** The field's type is a match stuck on `n` whose arms answer `S(n)` and a call of `R`, which answers `S(n)` again: the walk reads each arm, so the path reaches `S` by either. The control holds itself through `Option` in each arm, and stands.
#[test]
fn a_record_holding_itself_through_a_stuck_match_and_a_recursion_is_refused() {
    control(
        r#"
        use /std/{Nat, Option}

        def R(X: Type, k: Nat) -> Type => match k | 0 => Option(X) | _ => {Nat, R(X, k - 1)} end;

        struct S(n: Nat): Type {
            next: match n | 0 => Option(S(n)) | _ => {Nat, R(S(n), n)} end,
        }

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[
        ("| 0 => Option(X)", "| 0 => X"),
        ("| 0 => Option(S(n))", "| 0 => S(n)"),
    ])
    .by_elaborator_in("/S", |error| matches!(error, Error::HoldsItself { .. }));
}

// **A record that holds itself through a parameter a recursion hands on is refused where it is declared.** `S`'s field is a call of `R`, which answers the parameter `S` hands it, so `T`, handing `S` itself there, has a field of an `S(T, 3)` be a `T`. It is refused at every argument, `S(T, 0)` too, whose values would end where `R` answers `{}` at nought, and through a recursion that leads back to another, `Out`'s parameter being held by `In`. Each control holds the parameter through `Option`, and stands.
#[test]
fn a_record_holding_itself_through_a_parameter_a_recursion_hands_on_is_refused() {
    let nearest = control(
        r#"
        use /std/{Nat, Option}

        def R(X: Type, k: Nat) -> Type => match k | 0 => Option(X) | j + 1 => {Nat, R(X, j)} end;

        struct S(X: Type, n: Nat): Type { f: R(X, n) }

        struct T: Type { s: S(T, 3) }

        /std/print("ok")
        "#,
        b"ok",
    );
    let nested = control(
        r#"
        use /std/{Nat, Option}

        def Out(Y: Type, k: Nat) -> Type =>
            match k
            | 0 => Nat
            | j + 1 => In(Y, j, j)
            end;
        def In(Y: Type, j: Nat, i: Nat) -> Type =>
            match i
            | 0 => Option(Y)
            | h + 1 => {Out(Y, j), In(Y, j, h)}
            end;

        struct S(X: Type, n: Nat): Type { f: Out(X, n) }

        struct T: Type { s: S(T, 3) }

        /std/print("ok")
        "#,
        b"ok",
    );

    for refused in [
        nearest.refused(&[("| 0 => Option(X)", "| 0 => X")]),
        nearest.refused(&[
            (
                "| 0 => Option(X) | j + 1 => {Nat, R(X, j)}",
                "| 0 => {} | j + 1 => {X, R(X, j)}",
            ),
            ("S(T, 3)", "S(T, 0)"),
        ]),
        nested.refused(&[("| 0 => Option(Y)", "| 0 => Y")]),
    ] {
        refused.by_elaborator_in("/T", |error| matches!(error, Error::HoldsItself { .. }));
    }
}

// **Whether a record holds itself does not follow the order its group is read in.** `B` and the record beside it each hold a call of `R` that answers `B`: what the call reaches is said of it and not of the record it was first met in, so `B` is refused under its own field whether the other is named before it or after. The control's own call answers `Option(B)`, and stands.
#[test]
fn a_record_holding_itself_through_a_call_another_record_holds_is_refused() {
    for (other, first) in [("A", "/A"), ("Z", "/B")] {
        control(
            &fill!(
                r#"
                use /std/{Nat, Option}

                def R(X: Type, k: Nat) -> Type => match k | 0 => X | j + 1 => R(X, j) end;

                struct ${other}: Type { n: Nat, f: R(B, n) }

                struct B: Type { n: Nat, back: Option(${other}), g: R(Option(B), n) }

                /std/print("ok")
                "#,
                other
            ),
            b"ok",
        )
        .refused(&[("g: R(Option(B), n)", "g: R(B, n)")])
        // Raised in the recursion of the two, which goes by its first in the order of names, and of `B`.
        .by_elaborator_in(
            first,
            |error| matches!(error, Error::HoldsItself { name, .. } if *name == global("/B")),
        );
    }
}

// **A record that holds one member of a recursion is read by that member.** `R2` answers `R1` under `Option` alone, which ends the path, so `B` holding a call of `R2` holds nothing of what `R1` answers, `B` itself among it, and stands. Holding a call of `R1`, it is refused.
#[test]
fn a_record_holding_one_member_of_a_recursion_is_read_by_that_member() {
    control(
        r#"
        use /std/{Nat, Option}

        def R1(X: Type, k: Nat) -> Type => match k | 0 => {} | j + 1 => {X, R2(X, j)} end;
        def R2(X: Type, k: Nat) -> Type => match k | 0 => {} | j + 1 => Option(R1(X, j)) end;

        struct B: Type { n: Nat, g: R2(B, n) }

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[("g: R2(B, n)", "g: R1(B, n)")])
    .by_elaborator_in("/B", |error| matches!(error, Error::HoldsItself { .. }));
}

// **Records that each name every other are judged together.** Each of twenty hands the nineteen others, at the record's own parameter, to `R2`, which answers `R1` under `Option` alone, `R1` answering what it is handed: each record's climb leads into every other's, and one is climbed again only where what is known of another rose, not once inside each climb of each other, so they stand and are judged at once. Holding calls of `R1`, they are refused, and so holding calls of `N1`, which answers what it is handed through a recursion that leads back to it.
#[test]
fn records_that_each_name_every_other_are_judged_together() {
    let record = |own: usize, held: &str| {
        let others = (0..20)
            .filter(|other| *other != own)
            .map(|other| fill!("S${other}(X)", other))
            .collect::<Vec<_>>()
            .join(", ");
        fill!(
            "struct S${own}(X: Type): Type { n: Nat, g: ${held}({${others}}, n) }",
            own,
            held,
            others
        )
    };
    let records = |held: &str| {
        (0..20)
            .map(|own| record(own, held))
            .collect::<Vec<_>>()
            .join("\n")
    };

    let accepted = records("R2");
    let control = control(
        &fill!(
            r#"
            use /std/{Nat, Option}

            def R1(X: Type, k: Nat) -> Type => match k | 0 => {} | j + 1 => {X, R2(X, j)} end;
            def R2(X: Type, k: Nat) -> Type => match k | 0 => {} | j + 1 => Option(R1(X, j)) end;
            def N1(X: Type, k: Nat) -> Type => match k | 0 => {} | j + 1 => N2(X, j, j) end;
            def N2(X: Type, j: Nat, m: Nat) -> Type =>
                match m | 0 => {} | l + 1 => {X, N1(X, j), N2(X, j, l)} end;

            ${accepted}

            /std/print("ok")
            "#,
            accepted
        ),
        b"ok",
    );
    for held in ["R1", "N1"] {
        control
            .refused(&[(accepted.as_str(), records(held).as_str())])
            .by_elaborator_in(
                "/S0",
                |error| matches!(error, Error::HoldsItself { name, .. } if *name == global("/S0")),
            );
    }
}

// **A recursion's call stuck on a variable is its expansion in an arm.** The arm hands on the call, which is a neutral of its member's type. The refusal beside it swaps the expansion's components.
#[test]
fn a_recursions_stuck_call_is_its_expansion_in_an_arm() {
    control(
        r#"
        use /std/{Bool, Eq, Nat}

        def f(k : Nat) -> {Nat, Nat} => match k | 0 => (0, 1) | j + 1 => f(j) end;
        def expansion(c : Bool, n : Nat)
            -> Eq(@({Nat, Nat}))(
                match c
                | true =>
                    f(n)
                | false => (0, 0)
                end,
                match c
                | true =>
                    (f(n).0, f(n).1)
                | false => (0, 0)
                end)
            => Eq/refl();

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[("(f(n).0, f(n).1)", "(f(n).1, f(n).0)")])
    .by_elaborator_in("/expansion", |error| {
        matches!(error, Error::TypeMismatch { .. })
    });
}

// **A recursion's stuck call types the arms of its elimination.** `last(t, n)` unfolds to a stuck call of `f`, which is what the elimination is of. Its arm's binders are opened at the types the constructor gives them only where the call is typed by its member, and two proofs they bind are one. The refusal beside it binds two numbers.
#[test]
fn a_recursions_stuck_call_types_the_arms_of_its_elimination() {
    control(
        r#"
        use /std/{Eq, Nat}
        use /std/Bool/{Holds}

        induct Pair: Type
        | two(a: Holds(0 < 1), b: Holds(0 < 1))
        end

        def f(t: Pair, k: Nat) -> Pair => match k | 0 => t | j + 1 => f(t, j) end;
        def last(t: Pair, n: Nat) -> Pair =>
            f(t, n);

        def handed(t: Pair, n: Nat)
            -> Eq(@({Holds(0 < 1), Nat}))(
                match last(t, n) | two(a, b) => (a, 1) end,
                match last(t, n) | two(a, b) => (b, 1) end)
            => Eq/refl();

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[
        (
            "two(a: Holds(0 < 1), b: Holds(0 < 1))",
            "two(a: Nat, b: Nat)",
        ),
        ("Eq(@({Holds(0 < 1), Nat}))", "Eq(@({Nat, Nat}))"),
    ])
    .by_elaborator_in("/handed", |error| {
        matches!(error, Error::TypeMismatch { .. })
    });
}

// **A `let` before the `match` that sticks hides no type.** The body is a `let` as written, which no lookup types, and the stuck `match` once reduced.
#[test]
fn a_stuck_match_past_a_let_types_the_arms_of_its_elimination() {
    control(
        r#"
        use /std/{Eq, Nat}
        use /std/Bool/{Holds}

        induct Pair: Type
        | two(a: Holds(0 < 1), b: Holds(0 < 1))
        end

        def f(t: Pair, k: Nat) -> Pair => match k | 0 => t | j + 1 => f(t, j) end;
        def last(t: Pair, n: Nat) -> Pair =>
            let m = n;
            match m | 0 => t | j + 1 => f(t, j) end;

        def handed(t: Pair, n: Nat)
            -> Eq(@({Holds(0 < 1), Nat}))(
                match last(t, n) | two(a, b) => (a, 1) end,
                match last(t, n) | two(a, b) => (b, 1) end)
            => Eq/refl();

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[
        (
            "two(a: Holds(0 < 1), b: Holds(0 < 1))",
            "two(a: Nat, b: Nat)",
        ),
        ("Eq(@({Holds(0 < 1), Nat}))", "Eq(@({Nat, Nat}))"),
    ])
    .by_elaborator_in("/handed", |error| {
        matches!(error, Error::TypeMismatch { .. })
    });
}

// **Conversion is transitive at a struct whose fields guards fix.** Two neutrals at a struct the checker has judged are projected, as two at a record are, so where guards fix `a`'s and `b`'s fields at one value each meets the literal of that value and each meets the other. Compared by their heads, two neutrals at `P` met the literal and were apart, in both checkers; and `S`, which holds itself through an `Option`, was the same, as a guard drawn by whether a struct names itself would have kept it. Each refusal beside the control drops one guard, so that a field of `b` is no longer fixed and the two are apart.
#[test]
fn a_chain_through_a_struct_whose_fields_guards_fix_converts() {
    let control = control(
        r#"
        use /std/{Bool, Eq, Option}

        struct P: Type { x: Bool, y: Bool }

        struct S: Type { x: Bool, next: Option(S) }

        def pair(a: P, b: P) -> Bool =>
            match
            | a.x, a.y, b.x, b.y =>
                let _: Eq()(a, P { x = true, y = true }) = Eq/refl();
                let _: Eq()(P { x = true, y = true }, b) = Eq/refl();
                let _: Eq()(a, b) = Eq/refl();
                true
            | _ => false
            end;

        def list(a: S, b: S) -> Bool =>
            match
            | a.x, b.x, let none() = a.next, let none() = b.next =>
                let _: Eq()(a, S { x = true, next = Option/none() }) = Eq/refl();
                let _: Eq()(S { x = true, next = Option/none() }, b) = Eq/refl();
                let _: Eq()(a, b) = Eq/refl();
                true
            | _ => false
            end;

        /std/print("ok")
        "#,
        b"ok",
    );
    for (from, to, at) in [
        ("| a.x, a.y, b.x, b.y =>", "| a.x, a.y, b.x =>", "/pair"),
        (
            "| a.x, b.x, let none() = a.next, let none() = b.next =>",
            "| a.x, b.x, let none() = a.next =>",
            "/list",
        ),
    ] {
        control
            .refused(&[(from, to)])
            .by_elaborator_in(at, |error| matches!(error, Error::TypeMismatch { .. }));
    }
}

// **Conversion is transitive in an arm, where the position gives its body no type.** The pair is compared at the type a lookup gives both sides, so two neutrals whose components, fields, or values at a proof guards fix meet there as they do at a goal of that type, each meeting the literal and each other. Each refusal beside the control drops one guard, so that one of the two is no longer fixed and they are apart.
#[test]
fn a_chain_through_what_guards_fix_converts_in_an_arm() {
    let control = control(
        r#"
        use /std/{Bool, Eq, Nat}
        use /std/Bool/{Holds}

        struct P: Type { x: Bool, y: Bool }

        def record(a: {Bool, Bool}, b: {Bool, Bool}, c: Bool) -> Bool =>
            match
            | a.0, a.1, b.0, b.1 =>
                let _: Eq()(
                    match c | true => a | false => a end,
                    match c | true => (true, true) | false => a end) = Eq/refl();
                let _: Eq()(
                    match c | true => (true, true) | false => a end,
                    match c | true => b | false => a end) = Eq/refl();
                let _: Eq()(
                    match c | true => a | false => a end,
                    match c | true => b | false => a end) = Eq/refl();
                true
            | _ => false
            end;

        def structure(a: P, b: P, c: Bool) -> Bool =>
            match
            | a.x, a.y, b.x, b.y =>
                let _: Eq()(
                    match c | true => a | false => a end,
                    match c | true => P { x = true, y = true } | false => a end) = Eq/refl();
                let _: Eq()(
                    match c | true => P { x = true, y = true } | false => a end,
                    match c | true => b | false => a end) = Eq/refl();
                let _: Eq()(
                    match c | true => a | false => a end,
                    match c | true => b | false => a end) = Eq/refl();
                true
            | _ => false
            end;

        def call(r: (Bool) -> {Bool, Bool}, s: (Bool) -> {Bool, Bool}, c: Bool) -> Bool =>
            match
            | r(true).0, r(true).1, s(true).0, s(true).1 =>
                let _: Eq()(
                    match c | true => r(true) | false => r(false) end,
                    match c | true => (true, true) | false => r(false) end) = Eq/refl();
                let _: Eq()(
                    match c | true => (true, true) | false => r(false) end,
                    match c | true => s(true) | false => r(false) end) = Eq/refl();
                let _: Eq()(
                    match c | true => r(true) | false => r(false) end,
                    match c | true => s(true) | false => r(false) end) = Eq/refl();
                true
            | _ => false
            end;

        def function(
            f: (Holds(0 < 1)) -> Bool,
            g: (Holds(0 < 1)) -> Bool,
            p: Holds(0 < 1),
            c: Bool,
        ) -> Bool =>
            match
            | f(p), g(p) =>
                let _: Eq()(
                    match c | true => f | false => f end,
                    match c | true => (_: Holds(0 < 1)) => true | false => f end) = Eq/refl();
                let _: Eq()(
                    match c | true => (_: Holds(0 < 1)) => true | false => f end,
                    match c | true => g | false => f end) = Eq/refl();
                let _: Eq()(
                    match c | true => f | false => f end,
                    match c | true => g | false => f end) = Eq/refl();
                true
            | _ => false
            end;

        /std/print("ok")
        "#,
        b"ok",
    );
    for (from, to, at) in [
        ("| a.0, a.1, b.0, b.1 =>", "| a.0, a.1, b.0 =>", "/record"),
        (
            "| a.x, a.y, b.x, b.y =>",
            "| a.x, a.y, b.x =>",
            "/structure",
        ),
        (
            "| r(true).0, r(true).1, s(true).0, s(true).1 =>",
            "| r(true).0, r(true).1, s(true).0 =>",
            "/call",
        ),
        ("| f(p), g(p) =>", "| f(p) =>", "/function"),
    ] {
        control
            .refused(&[(from, to)])
            .by_elaborator_in(at, |error| matches!(error, Error::TypeMismatch { .. }));
    }
}

// **A type only an arm's case reveals gives a pair none, so conversion stays transitive at it.** `Sel({}, maybe)` is the unit in the `some` arm alone, and conversion assumes no case equation: `()` and `u`, each at the unit, are one wherever they stand, and `x` at the stuck type is neither, in the arm and as an argument of a function whose parameter has that type. Held equal to the literal by the literal's shape, `x` was `()` and `()` was `u`, where `x` was not `u`.
#[test]
fn a_value_at_a_type_only_its_arm_reveals_is_no_unit_there() {
    let control = control(
        r#"
        use /std/{Eq, Nat, Option}

        def Sel(A: Type, maybe: Option(Nat)) -> Type =>
            match maybe | some(_) => A | none() => Nat end;

        def arm(maybe: Option(Nat), x: Sel({}, maybe), u: {})
            -> Eq(@(Sel({}, maybe)))(
                match maybe | some(_) => () | none() => 0 end,
                match maybe | some(_) => u | none() => 0 end)
            => Eq/refl();

        def argument(maybe: Option(Nat), x: Sel({}, maybe), u: {}, g: (Sel({}, maybe)) -> Nat)
            -> Eq(@Nat)(
                match maybe | some(_) => g(()) | none() => 0 end,
                match maybe | some(_) => g(u) | none() => 0 end)
            => Eq/refl();

        /std/print("ok")
        "#,
        b"ok",
    );
    for (from, to, at) in [
        ("some(_) => u ", "some(_) => x ", "/arm"),
        ("some(_) => () ", "some(_) => x ", "/arm"),
        ("g(u)", "g(x)", "/argument"),
        ("g(())", "g(x)", "/argument"),
    ] {
        control
            .refused(&[(from, to)])
            .by_elaborator_in(at, |error| matches!(error, Error::TypeMismatch { .. }));
    }
}

// Two calls of one function apart in a proof, in an arm whose case alone makes their type a record: they are one by their spines, and no type is asked of what they are. Compared at the arm's goal, they would be projected at a type no lookup reads of them, which the elaborator holds and the certifier cannot classify. The refusal beside it calls another function.
#[test]
fn two_calls_apart_in_a_proof_are_one_where_an_arm_reveals_their_type() {
    control(
        r#"
        use /std/{Eq, Nat, Option}
        use /std/Bool/{Holds}

        def Sel(A: Type, maybe: Option(Nat)) -> Type =>
            match maybe | some(_) => A | none() => Nat end;

        def apart(
            maybe: Option(Nat),
            p: Holds(0 < 1),
            q: Holds(0 < 1),
            f: (Holds(0 < 1)) -> Sel({A: Type, held: A}, maybe),
            h: (Holds(0 < 1)) -> Sel({A: Type, held: A}, maybe),
        )
            -> Eq(@(Sel({A: Type, held: A}, maybe)))(
                match maybe | some(_) => f(p) | none() => 0 end,
                match maybe | some(_) => f(q) | none() => 0 end)
            => Eq/refl();

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[("f(q)", "h(q)")])
    .by_elaborator_in("/apart", |error| {
        matches!(error, Error::TypeMismatch { .. })
    });
}
