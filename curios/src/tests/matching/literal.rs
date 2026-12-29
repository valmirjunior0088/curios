//! A literal pattern is realized at its column's type, as a literal term is at its expected one, and a numeral's sign names an `Int`.

use {crate::test_support::*, curios_common::fill};

/// A `Bool` is taken apart by `0` and `1`, its `false` and `true`, beside the truth values themselves and in a row typed by its own walk, and each arm knows the value it took.
#[test]
fn a_bool_is_taken_apart_by_its_numerals() {
    let source = r#"
        use /std/{Bool, Eq, List, Nat, Str}
        def bit(b: Bool) -> Nat => match b | 0 => 0 | 1 => 1 end;
        def mixed(b: Bool) -> Nat => match b | 0 => 10 | true => 11 end;
        def both(b: Bool, c: Bool) -> Nat => match (b, c) | (0, 0) => 1 | (_, 1) => 2 | (1, 0) => 3 end;
        def T(c: Bool) -> Type => match c | true => Nat | false => Str end;
        def pick(b: Bool, c: Bool) -> T(c) => match (b, c) | (0, 0) => "zero" | (_, 1) => 7 | (1, 0) => "one" end;
        def known(b: Bool) -> Eq()(b, Bool/not(Bool/not(b))) => match b | 0 => Eq/refl() | 1 => Eq/refl() end;
        let () = /std/print(Str/join(List/map([bit(false), bit(true), mixed(false), mixed(true), both(false, false), both(false, true), both(true, true), both(true, false)], Nat/to_str), " "))!;
        /std/print(Str/join(["", pick(false, false), Nat/to_str(pick(false, true)), pick(true, false)], " "))
        "#;

    assert_eq!(run(source), b"0 1 10 11 1 2 2 3 zero 7 one");
}

/// A numeral pattern is refused where its column's type has no value it spells: one written with a sign is an `Int`'s, a `Bool` is `0` or `1`, and a successor takes only a `Nat` apart.
#[test]
fn a_numeral_pattern_is_refused_where_its_column_has_no_value_it_spells() {
    for (declaration, refusal) in [
        (
            "def f(n: Nat) -> Nat => match n | +1 => 1 | _ => 0 end;",
            "`+1` takes an `Int` apart by its value",
        ),
        (
            "def f(b: Byte) -> Nat => match b | -1 => 1 | _ => 0 end;",
            "`-1` takes an `Int` apart by its value",
        ),
        (
            "def f(b: Bool) -> Nat => match b | +1 => 1 | _ => 0 end;",
            "`+1` takes an `Int` apart by its value",
        ),
        (
            "def f(b: Bool) -> Nat => match b | 0 => 0 | 2 => 1 | _ => 2 end;",
            "`2` is no `Bool`",
        ),
        (
            "def f(b: Bool) -> Nat => match b | 'a' => 1 | _ => 0 end;",
            "takes a `Nat`, a `Byte` or a `Char` apart",
        ),
        (
            "def f(b: Bool) -> Nat => match b | 0 => 0 | p + 1 => 1 end;",
            "`p + 1` takes a `Nat` apart by its predecessor",
        ),
    ] {
        let error = error(&fill!(
            r#"
            use /std/{Bool, Byte, Nat}
            ${declaration}
            /std/print("ok")
            "#,
            declaration
        ));
        assert!(
            error.contains(refusal),
            "{declaration}: unexpected error: {error}"
        );
    }
}

/// An `Int` is taken apart by its signed keys: each arm knows the value it took, so `Eq/refl()` proves `Eq()(i, -1)` in `| -1 =>`, and the arm past the keys knows its value is none of them, so `Int/NonZero(i)` holds past `| +0 =>`.
#[test]
fn an_int_is_taken_apart_by_its_signed_keys() {
    let source = r#"
        use /std/{Eq, Int, List, Nat, Str}
        def name(i: Int) -> Str => match i | -1 => "minus one" | +0 => "zero" | +2 => "two" | _ => "other" end;
        def at(i: Int, @same: Eq()(i, -1)) -> Nat => 1;
        def known(i: Int) -> Nat => match i | -1 => at(i, @Eq/refl()) | _ => 0 end;
        def need(i: Int, @ok: Int/NonZero(i)) -> Nat => Int/abs(i);
        def past(i: Int) -> Nat => match i | +0 => 0 | _ => need(i) end;
        let () = /std/print(Str/join(List/map([-1, +0, +2, +7], name), " "))!;
        /std/print(Str/join(["", Nat/to_str(known(-1)), Nat/to_str(known(+3)), Nat/to_str(past(-5))], " "))
        "#;

    assert_eq!(run(source), b"minus one zero two other 1 0 5");
}

/// An `Int`'s key is written with its sign, so a numeral without one and a character are refused there, naming the key a reader means, and a successor takes only a `Nat` apart. A key written twice is an unreachable arm, and a dispatch with no arm past its keys names the key of least magnitude no row writes, the nonnegative first.
#[test]
fn an_int_column_refuses_what_no_signed_key_spells() {
    for (declaration, refusal) in [
        (
            "def f(i: Int) -> Nat => match i | 1 => 1 | _ => 0 end;",
            "is written with its sign: `+1`",
        ),
        (
            "def f(i: Int) -> Nat => match i | 'a' => 1 | _ => 0 end;",
            "is written with its sign: `+97`",
        ),
        (
            "def f(i: Int) -> Nat => match i | p + 1 => 1 | _ => 0 end;",
            "`p + 1` takes a `Nat` apart by its predecessor",
        ),
        (
            "def f(i: Int) -> Nat => match i | -1 => 1 | +3 => 2 | +3 => 3 | _ => 0 end;",
            "unreachable arm",
        ),
        (
            "def f(i: Int) -> Nat => match i | -1 => 1 | +1 => 2 end;",
            "no arm matches `+0`",
        ),
        (
            "def f(i: Int) -> Nat => match i | +0 => 1 | +1 => 2 end;",
            "no arm matches `-1`",
        ),
    ] {
        let error = error(&fill!(
            r#"
            use /std/{Int, Nat}
            ${declaration}
            /std/print("ok")
            "#,
            declaration
        ));
        assert!(
            error.contains(refusal),
            "{declaration}: unexpected error: {error}"
        );
    }
}

/// A part of a value nobody named is told by a refused bound through the named value it is part of, whatever left it nameless: that value is told as it is with the part at the key it is none of, or at the number found for it, a statement over it is written over the name, and a fact nobody named is told by what it states. A part that is all a call in a fact comes to is told as that call. The length of a run left blank is told as the length of the run it ends, and of one with a name as that name's. A part taken apart twice is told of a value that holds it, a field of a part as a part of its own, two parts of one value together, a part with a name under that name, and a name a later one hides tells nothing.
#[test]
fn a_part_nobody_named_is_told_through_the_value_it_is_part_of() {
    for (declaration, told, never) in [
        (
            "def f(o: Option(Nat), n: Nat, @_: Holds(held(o) + n <= 5)) -> Nat => match o | some(3) => 0 | some(_) => told(n < 4) | none() => 0 end;",
            &[
                "`o` is none of `Option/some(3)`",
                "it fails at:\n│    `n = 4`\n│    `o = Option/some(0)`",
            ][..],
            "?⁰",
        ),
        (
            "def f(n: Nat, _: Nat, @_: Holds(0 < n)) -> Nat => match n | _ + 1 => told(n < 4) end;",
            &["a hypothesis: `0 < n`", "it fails at `n = 4`"],
            "?⁰",
        ),
        (
            "def f(o: Option(Nat), n: Nat, @_: Holds(held(o) + n <= 6)) -> Nat => match o | some(3) => 0 | some(_ + 1) => told(n < 4) | _ => 0 end;",
            &["`o` is none of `Option/some(3)`", "`o = Option/some(1)`"],
            "?⁰",
        ),
        (
            "def f(o: Option(Nat), n: Nat) -> Nat => match o | some(m) => match m | 3 => 0 | _ + 1 => told(n < 4) | 0 => 0 end | none() => 0 end;",
            &["is none of `", "it fails at `n = 4`"],
            "?⁰",
        ),
        (
            "def f(o: Option(Char), n: Nat, @_: Holds(code(o) + n <= 5)) -> Nat => match o | some('a') => 0 | some(_) => told(n < 4) | none() => 0 end;",
            &[
                "`o` is none of `Option/some('a')`",
                r"`o = Option/some('\u{0}')`",
            ],
            "?⁰",
        ),
        (
            "def f(t: Two, n: Nat, @_: Holds(sum(t) + n <= 4)) -> Nat => match t | two(_, _) => told(n < 4) end;",
            &["a hypothesis: `sum(t) + n <= 4`", "`t = Two/two(0, 0)`"],
            "?⁰",
        ),
        (
            "def f(t: Two, n: Nat, @_: Holds(sum(t) < 9)) -> Nat => match t | two(_, y) => told(n + y < 4) end;",
            &["`t = Two/two(0, y)`"],
            "?⁰",
        ),
        (
            "def f(t: Two, n: Nat, @_: Holds(one(t) + n <= 5)) -> Nat => match t | two(3, _) => 0 | two(_, _) => told(n < 4) end;",
            &["`t` is none of `Two/two(3, ", "`t = Two/two(0, "],
            "an arm not taken",
        ),
        (
            "def f(t: Two, n: Nat, @_: Holds(one(t) + n <= 5), @_: Holds(3 <= other(t))) -> Nat => match t | two(_, _) => told(n < 4) end;",
            &["`t = Two/two(0, 2)`"],
            "?⁰",
        ),
        (
            "def left(o: Option({Nat, Nat})) -> Nat => match o | some((a, _)) => a + 1 | none() => 0 end; def right(o: Option({Nat, Nat})) -> Nat => match o | some((_, b)) => b + 1 | none() => 0 end; def f(o: Option({Nat, Nat}), n: Nat, @_: Holds(left(o) + n <= 5), @_: Holds(3 <= right(o))) -> Nat => match o | some((_, _)) => told(n < 4) | none() => 0 end;",
            &["`o = Option/some((0, 2))`"],
            "?⁰",
        ),
        (
            "def deep(o: Option({{Nat, Nat}, Nat})) -> Nat => match o | some(((_, b), _)) => b + 1 | none() => 0 end; def last(o: Option({{Nat, Nat}, Nat})) -> Nat => match o | some(((a, _), c)) => a + c + 1 | none() => 0 end; def f(o: Option({{Nat, Nat}, Nat}), n: Nat, @_: Holds(last(o) + n <= 5), @_: Holds(3 <= deep(o))) -> Nat => match o | some(_) => told(n < 4) | none() => 0 end;",
            &["`o = Option/some(((0, 2), 0))`"],
            "?⁰",
        ),
        (
            "def f(xs: List(Nat), n: Nat, @_: Holds(head(xs) + n <= 5), @_: Holds(3 <= second(xs))) -> Nat => match xs | [_, _] => told(n < 4) | _ => 0 end;",
            &["`xs = [0, 2]`"],
            "?⁰",
        ),
        (
            "def f(p: Packed, n: Nat, @_: Holds(whole(p) + n <= 4)) -> Nat => match p | pack(_, _) => told(n < 4) end;",
            &[
                "a hypothesis: `whole(p) + n <= 4`",
                "`p = Packed/pack(@?⁰, 0, 0)`",
            ],
            "`?⁰ = ",
        ),
        (
            "def f(p: Packed, n: Nat, @_: Holds(first(p) + n <= 4)) -> Nat => match p | pack(_, _) => told(n < 4) end;",
            &["a hypothesis: `first(p) + n <= 4`", "`first(p) = 0`"],
            "?⁰",
        ),
        (
            "def f(k: Nat, n: Nat, @_: Holds(0 < n)) -> Nat => match n | 0 => 0 | _ + 1 => let n = 9; told(k + n < 14) end;",
            &["a hypothesis: `0 < ?⁰ + 1`"],
            "`0 < n`",
        ),
        (
            "def f(xs: List(Nat)) -> Nat => match xs | [] => 0 | [_, .._] => told(List/length(xs) < 2) end;",
            &["it fails at `List/length(xs) = 2`"],
            "?⁰",
        ),
        (
            "def f(xs: List(Nat)) -> Nat => match xs | [] => 0 | _ => told(List/length(xs) < 2) end;",
            &["it fails at `List/length(xs) = 2`"],
            "?⁰",
        ),
        (
            "def f(b: Bytes) -> Nat => match b | 0x[] => 0 | 0x[_, .._] => told(Bytes/length(b) < 2) end;",
            &["the search finds it failing at `Bytes/length(b) = 2`"],
            "?⁰",
        ),
        (
            "def f(xs: List(Nat)) -> Nat => match xs | [] => 0 | [_, ..rest] => told(List/length(xs) < 2) end;",
            &["it fails at `List/length(rest) = 1`"],
            "`List/length(xs) = ",
        ),
    ] {
        let report = error(&fill!(
            r#"
            use /std/{Bool, Bytes, Char, List, Nat, Option}
            use /std/Bool/{Holds}
            induct Two: Type
            | two(a: Nat, b: Nat)
            end
            induct Packed: Type
            | pack(@size: Nat, one: Nat, two: Nat)
            end
            def sum(t: Two) -> Nat => match t | two(a, b) => a + b end;
            def whole(p: Packed) -> Nat => match p | pack(a, b) => a + b end;
            def first(p: Packed) -> Nat => match p | pack(a, _) => a end;
            def held(o: Option(Nat)) -> Nat => match o | some(m) => m + 1 | none() => 0 end;
            def code(o: Option(Char)) -> Nat => match o | some(c) => c.code + 1 | none() => 0 end;
            def one(t: Two) -> Nat => match t | two(a, _) => a + 1 end;
            def other(t: Two) -> Nat => match t | two(_, b) => b + 1 end;
            def head(xs: List(Nat)) -> Nat => match xs | [a, .._] => a + 1 | [] => 0 end;
            def second(xs: List(Nat)) -> Nat => match xs | [_, b, .._] => b + 1 | _ => 0 end;
            def told(b: Bool, @_: Holds(b)) -> Nat => 1;
            ${declaration}
            /std/print("ok")
            "#,
            declaration
        ));
        for line in told {
            assert!(report.contains(line), "{declaration}: {line}: {report}");
        }
        assert!(!report.contains(never), "{declaration}: {never}: {report}");
    }
}

/// A value no arm matches is told with what its reader wrote: the keys it is none of on one line, in the order of its rows, an outer match's ahead of a nested one's, each by its type's literal and a character by its own whatever it is a key of, and the value left as its type's literal. One with no name to tell it by has a line for each arm it did not take, and a guard is told as the comparison its author wrote.
#[test]
fn a_missing_arm_names_the_literals_its_value_is_none_of() {
    for (declaration, told) in [
        (
            "def f(k: Char) -> Nat => match k | 'b' => 1 | 'a' => 2 end;",
            &[
                r"`k` is none of `'b'`, `'a'`",
                r"they all hold at `k = '\u{0}'`",
            ][..],
        ),
        (
            "def f(k: Char) -> Nat => match k | 'b' => 1 | 'a' => 2 | _ => match k | 'd' => 3 | 'c' => 4 end end;",
            &["`k` is none of `'b'`, `'a'`, `'d'`, `'c'`"],
        ),
        (
            "def f(n: Nat) -> Nat => match n | 0x10 => 1 end;",
            &["`n` is none of `16`"],
        ),
        (
            "def f(y: Byte) -> Nat => match y | 0x07 => 1 end;",
            &["`y` is none of `0x07`", "they all hold at `y = 0x00`"],
        ),
        (
            "def f(y: Byte) -> Nat => match y | 'a' => 1 | '0' => 2 end;",
            &["`y` is none of `'a'`, `'0'`"],
        ),
        (
            "def f(i: Int) -> Nat => match i | +3 => 1 end;",
            &["`i` is none of `+3`", "they all hold at `i = +0`"],
        ),
        (
            "def f(n: Nat) -> Nat => match n | 0 => 1 | 7 => 2 end;",
            &["`n` is none of `0`, `7`", "they all hold at `n = 1`"],
        ),
        (
            "def f(k: Char, n: Nat) -> Nat => match k | 'a' => 1 | _ => match n | 7 => 2 end end;",
            &["`k` is none of `'a'`", "`n` is none of `7`"],
        ),
        (
            "def f(p: {Char, Nat}) -> Nat => match p | ('a', _) => 1 end;",
            &["`p.0` is none of `'a'`"],
        ),
        (
            "def f(o: Option(Char)) -> Nat => match o | none() => 0 | some('a') => 1 end;",
            &["`o` is none of `Option/some('a')`"],
        ),
        (
            "def f(n: Nat, k: Nat) -> Nat => match n | 0 => 0 | 7 => 1 | m + 1 => match k | 2 => 3 end end;",
            &["`n` is none of `7`", "`k` is none of `2`"],
        ),
        (
            "def f(s: Str, n: Nat) -> Nat => match n | j, j == 5 => 1 end;",
            &["a guard that failed, `n == 5`: `n != 5`"],
        ),
    ] {
        let error = error(&fill!(
            r#"
            use /std/{Byte, Char, Int, Nat, Option, Str}
            ${declaration}
            /std/print("ok")
            "#,
            declaration
        ));
        for fact in told {
            assert!(error.contains(fact), "{declaration}: {fact}: {error}");
        }
        for representation in [".code", ".valid", "to_nat"] {
            assert!(
                !error.contains(representation),
                "{declaration}: {representation}: {error}"
            );
        }
    }
}
