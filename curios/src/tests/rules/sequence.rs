//! A sequence fold answers alike at every spelling of its operands: what `Bytes` and `List` operations decide over a symbolic value, and what their rows let a bound or a validity discharge.

use {
    super::test_support::*,
    crate::test_support::*,
    curios_cert::Refusal,
    curios_common::{Qualifier, fill},
    curios_core::{Build, Global, Intrinsic, Item, Nat, Subterm, Term},
    curios_module::RootSource,
    curios_num::Binary,
    curios_pipeline::{Judging, test_support::*},
    curios_surface::Entrypoint,
    std::hash::{DefaultHasher, Hash, Hasher},
};

// The shapes a fold reads a `Bytes` value by: a fill of a successor opens with its atom, which is the cons `0x[a, ..fill]`, and the same run spelled as a snoc ends with it. The two are one value at every count, so a strip or a byte split that told them apart would refute at the symbolic count what `n = 0` makes `true`, and `absurd(0, 7, qed)` would be a closed inhabitant of `False`. What holds them is that a chunk facing an element is handed on, never clashed: the comparison stays a stuck `==`. The control states the hypothesis as its own conclusion, which at `n = 0` holds.
#[test]
fn a_fill_and_its_snoc_spelling_are_never_told_apart() {
    control(
        r#"
        use /std/{Nat, Byte, Bytes}
        use /std/Bool/{True, False, Holds}

        def absurd(n: Nat, a: Byte, h: Holds(Bytes/eql(Bytes/replicate(n + 1, a), 0x[..Bytes/replicate(n, a), a]))) -> Holds(Bytes/eql(Bytes/replicate(n + 1, a), 0x[..Bytes/replicate(n, a), a])) =>
            h;

        let at_zero = absurd(0, 7, True/qed());
        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[
        (") -> Holds(Bytes/eql(Bytes/replicate(n + 1, a), 0x[..Bytes/replicate(n, a), a])) =>", ") -> False =>"),
    ])
    .by_elaborator_in("/absurd", |error| matches!(error, curios_elab::Error::TypeMismatch { inferred, .. } if pinned(inferred) == "/sys/Bool/Holds(/sys/Bytes/eql(/sys/Bytes/replicate(n + 1, a), 0x[../sys/Bytes/replicate(n, a), a]))"));
}

// A fill of a count nothing decides may be the empty value, so it is no clash against `0x[]`, as a window of such a count is not (`a_window_that_may_be_empty_does_not_clash_with_the_empty_value`): the word strip reads it as one chunk of unknown length. Read as its leading atom, the arm would be excused and `absurd(0, 7, Eq/refl())` would prove `False`. The control's fill is of a successor, which opens with its atom and clashes.
#[test]
fn a_fill_that_may_be_empty_does_not_clash_with_the_empty_value() {
    control(
        r#"
        use /std/{Eq, Nat, Byte, Bytes}
        use /std/Bool/{False}

        def absurd(n: Nat, a: Byte, h: Eq()(Bytes/replicate(n + 1, a), 0x[])) -> False =>
            match h end;

        let bad = absurd;
        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[
        (
            "Bytes/replicate(n + 1, a), 0x[]",
            "Bytes/replicate(n, a), 0x[]",
        ),
        ("let bad = absurd;", "let bad = absurd(0, 7, Eq/refl());"),
    ])
    .by_elaborator_in("/absurd", |error| {
        matches!(
            error,
            curios_elab::Error::MatrixUncovered { indices, .. } if !indices.is_empty()
        )
    });
}

// A concatenation computes on its first operand and no further, so what holds of one past an operand that stands is a lemma of `/std` by induction on it and never a step: associativity and the right unit, a `Bytes` one and a `List` one here. Held as steps they would be laws both checkers decide beside the library that proves them. The control cites each lemma.
#[test]
fn a_law_past_a_standing_operand_is_its_lemma_and_no_step() {
    control(
        r#"
        use /std/{Eq, Bytes, List}

        def regrouped(a: Bytes, b: Bytes, c: Bytes) -> Eq()(0x[..0x[..a, ..b], ..c], 0x[..a, ..b, ..c]) =>
            Bytes/concat/assoc(a, b, c);

        def ended(@T: Type, a: List(T)) -> Eq()([..a, ..[]], a) =>
            List/concat/empty_r(a);

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[
        ("Bytes/concat/assoc(a, b, c)", "Eq/refl()"),
        ("List/concat/empty_r(a)", "Eq/refl()"),
    ])
    .by_elaborator_in("/regrouped", |error| matches!(error, curios_elab::Error::TypeMismatch { .. }))
    .by_elaborator_in("/ended", |error| matches!(error, curios_elab::Error::TypeMismatch { expected, .. } if pinned(expected) == "/sys/Eq(List(T))([..a, ..[]], a)"));
}

// A length's sum over a concatenation is `/std`'s lemma, and with it a fact a bound past an operand that may be empty follows only where it is not strict: the sum's shared summand cancels, and `1 <= Bytes/length(c)` is what a strict one leaves, which nothing gives. Discharged anyway, `longer(0x[], 0x[])` would be a closed proof of `0 < 0`. The control's bound is not strict, and what is left, `0 <= Bytes/length(c)`, holds.
#[test]
fn a_length_past_an_operand_that_may_be_empty_is_no_strict_bound() {
    control(
        r#"
        use /std/{Bytes, prove}
        use /std/Bool/{Holds}

        def longer(b: Bytes, c: Bytes) -> Holds(Bytes/length(b) <= Bytes/length(0x[..b, ..c])) =>
            let sum = Bytes/concat/length(b, c);
            prove();

        let at = longer(0x[], 0x[]);
        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[
        ("Bytes/length(b) <= Bytes/length(", "Bytes/length(b) < Bytes/length("),
    ])
    .by_elaborator_in("/longer", |error| matches!(error, curios_elab::Error::UndischargedBound { bound, .. } if pinned(bound) == "/sys/Bool/Holds(/sys/Bytes/length(b) < /sys/Bytes/length(0x[..b, ..c]))"));
}

// `map` by the identity is the list itself, `/std`'s `List/map/identity`, and the lemma meets a map only by a function whose body reduces to its binder: `v - 1 + 1` is `v` everywhere but at `0`, where truncation makes it `1`. Read as the identity, `moved([0])` would hold `[1]` one value with `[0]`. The control maps by `v + 1 - 1`, which is `v` everywhere.
#[test]
fn a_map_by_a_function_that_is_the_identity_almost_everywhere_is_not_its_list() {
    control(
        r#"
        use /std/{Nat, List, Eq}

        def moved(xs: List(Nat)) -> Eq()(List/map(xs, (v: Nat) => v + 1 - 1), xs) =>
            List/map/identity(xs);

        def sum(ys: List(Nat)) -> Nat => List/fold(ys, 0, (y: Nat, acc: Nat) => y + acc);

        def at_zero: Eq()(sum(List/map([0], (v: Nat) => v + 1 - 1)), sum([0])) =
            Eq/cong(sum, moved([0]));

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[
        ("List/map(xs, (v: Nat) => v + 1 - 1)", "List/map(xs, (v: Nat) => v - 1 + 1)"),
        ("List/map([0], (v: Nat) => v + 1 - 1)", "List/map([0], (v: Nat) => v - 1 + 1)"),
    ])
    .by_elaborator_in("/moved", |error| matches!(error, curios_elab::Error::TypeMismatch { expected, .. } if pinned(expected) == "/sys/Eq(List(Nat))(/sys/List/map(@?, @Nat, xs, (v) => v - 1 + 1), xs)"));
}

// A left fold over a concatenation threads its accumulator through the operands in order, `/std`'s `List/fold/concat`; read in the other order, the fold of `[1] ++ [2]` by a step that does not commute would be `21` where it is `12`. The control states the order the lemma threads.
#[test]
fn a_fold_over_a_concatenation_threads_its_operands_in_order() {
    control(
        r#"
        use /std/{Nat, List, Eq}

        def step(x: Nat, acc: Nat) -> Nat => acc * 10 + x;

        def swapped(xs: List(Nat), ys: List(Nat)) -> Eq()(List/fold([..xs, ..ys], 0, step), List/fold(ys, List/fold(xs, 0, step), step)) =>
            List/fold/concat(xs, ys, 0, step);

        let at = swapped([1], [2]);
        /std/print(Nat/to_str(List/fold([1, 2], 0, step)))
        "#,
        b"12",
    )
    .refused(&[
        ("List/fold(ys, List/fold(xs, 0, step), step)", "List/fold(xs, List/fold(ys, 0, step), step)"),
    ])
    .by_elaborator_in("/swapped", |error| matches!(error, curios_elab::Error::TypeMismatch { inferred, expected, .. } if pinned(inferred) == "/sys/Eq(Nat)(/sys/List/fold(@?, @?, [..xs, ..ys], 0, /step), /sys/List/fold(@?, @?, ys, /sys/List/fold(@?, @?, xs, 0, /step), /step))" && pinned(expected) == "/sys/Eq(Nat)(/sys/List/fold(@?, @?, [..xs, ..ys], 0, /step), /sys/List/fold(@?, @?, xs, /sys/List/fold(@?, @?, ys, 0, /step), /step))"));
}

// A pointwise operation reads the bytes its operands' runs spell, wherever the runs past the fusion cap split them: `not` over a 65-byte run beside a 66-byte one flips the first 65 bytes of one value and the next 66 of the other. A fold that placed the seam at 64 would answer `misaligned`; carried along `grouping` to the same bytes grouped otherwise, the claim becomes `not(regrouped) == misaligned`, which the fold over the other grouping refutes, so the closing term would be a proof of `False`. The control claims the bytes the runs spell, flipped.
#[test]
fn a_pointwise_operation_answers_the_bytes_its_runs_spell_wherever_they_split() {
    control(
        r#"
        use /std/{Bytes, Eq}
        use /std/Bool/{True, Holds}

        def spelled : Bytes = 0x[..Bytes/replicate(65, 0x0F), ..0x[], ..Bytes/replicate(66, 0x3C)];
        def regrouped : Bytes = 0x[..Bytes/replicate(60, 0x0F), ..0x[..Bytes/replicate(5, 0x0F), ..Bytes/replicate(66, 0x3C)]];
        def flipped : Bytes = 0x[..Bytes/replicate(65, 0xF0), ..Bytes/replicate(66, 0xC3)];

        def claimed : Holds(Bytes/eql(Bytes/not(spelled), flipped)) = True/qed();
        def grouping : Eq()(spelled, regrouped) = Eq/refl();

        let carried = Eq/subst((z: Bytes) => Holds(Bytes/eql(Bytes/not(z), flipped)), grouping, claimed);
        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[
        ("0x[..Bytes/replicate(65, 0xF0), ..Bytes/replicate(66, 0xC3)]", "0x[..Bytes/replicate(64, 0xF0), ..Bytes/replicate(67, 0xC3)]"),
    ])
    .by_elaborator_in("/claimed", |error| matches!(error, curios_elab::Error::TypeMismatch { .. }));
}

// Two runs combine byte by byte only where they are as long as each other: the shorter is not padded and the longer is not cut.
#[test]
fn two_runs_of_two_lengths_do_not_combine() {
    control(
        r#"
        use /std/{Bytes}
        def combined : Bytes = Bytes/xor(0x[7, 7], 0x[1, 2]);
        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[(
        "Bytes/xor(0x[7, 7], 0x[1, 2])",
        "Bytes/xor(0x[7], 0x[1, 2])",
    )])
    .by_elaborator_in("/combined", |error| {
        matches!(error, curios_elab::Error::UndischargedBound { .. })
    });
}

// Runs past the fusion cap stay a concatenation, and two such values are compared by the bytes they spell, not by the node that holds them: `0x[..run, 0x01]` and `0x[..run, 0x02]` share 65 bytes and part at the last. Held one value, `merged` would carry a decided equality of the two to its negation. The control equates the run with the same bytes grouped otherwise.
#[test]
fn runs_past_the_fusion_cap_that_part_at_their_last_byte_are_two_values() {
    control(
        r#"
        use /std/{Bytes, Eq}
        use /std/Bool/{True, Holds}

        def run : Bytes = Bytes/replicate(65, 0x00);
        def merged : Eq()(0x[..run, 0x01], 0x[..Bytes/replicate(64, 0x00), 0x00, 0x01]) = Eq/refl();

        let carried = Eq/subst((z: Bytes) => Holds(Bytes/eql(z, 0x[..run, 0x01])), merged, True/qed());
        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[
        ("0x00, 0x01]) = Eq/refl()", "0x00, 0x02]) = Eq/refl()"),
    ])
    .by_elaborator_in("/merged", |error| {
        matches!(error, curios_elab::Error::TypeMismatch { .. })
    });
}

// A run's hash reads 32 bytes of it, so two 100-byte runs apart only at the byte with index 1, which none of those 32 is, hash alike, as the test asserts first. Every table a fold answers from keys a term by that hash and confirms it by the bytes, so `sum(marked)` is `1` in the declaration that met `sum(zeros)` first; a table that took the hash for the value would answer it `0` there and `1` everywhere else. The control states the sum, `1`.
#[test]
fn two_runs_whose_sampled_bytes_agree_are_still_two_values() {
    let hashed = |bytes: Vec<u8>| {
        let mut hasher = DefaultHasher::new();
        Binary::from_bytes(bytes).hash(&mut hasher);
        hasher.finish()
    };
    let mut marked = vec![0x00; 100];
    marked[1] = 0x01;
    assert_eq!(
        hashed(vec![0x00; 100]),
        hashed(marked),
        "the two runs hash alike, which is the case the program puts",
    );

    // Written out, since a run spelled past the fusion cap by anything but a literal is a concatenation and no one run.
    let marked = format!("0x[0x00, 0x01{rest}]", rest = ", 0x00".repeat(98));

    control(
        &fill!(
        r#"
        use /std/{Bytes, Nat, Byte, Eq}
        use /std/Bool/{True, Holds}

        def zeros : Bytes = Bytes/replicate(100, 0x00);
        def marked : Bytes = ${marked};
        def sum(z: Bytes) -> Nat => Bytes/fold(z, 0, (h: Byte, acc: Nat) => acc + Byte/to_nat(h));

        def conflated : Eq()(sum(zeros) + sum(marked), 1) = Eq/refl();

        /std/print(Nat/to_str(sum(zeros) + sum(marked)))
        "#,
        marked
        ),
        b"1",
    )
    .refused(&[
        ("+ sum(marked), 1)", "+ sum(marked), 0)"),
    ])
    .by_elaborator_in("/conflated", |error| matches!(error, curios_elab::Error::TypeMismatch { expected, parted: Some(parted), .. } if pinned(expected) == "/sys/Eq(Nat)(/sum(/zeros) + /sum(/marked), 0)" && parted.pair.each_ref().map(pinned) == ["1", "0"]));
}

// `Str` and `Char` carry their validity as a hidden field the literal fills only where the decision reduces to `True`. UTF-8's `ED A0 80` encodes the surrogate `U+D800`: `ED` admits only `80..=9F` after it, where every other three-byte lead but `E0` admits `80..=BF`, and a scan that let it take that range would hand `Str/Valid/decode_head` a `Char` whose own validity is `False`. The controls are the last values before the surrogates, `ED 9F 80` and `U+D7FF`.
#[test]
fn a_surrogate_is_neither_text_nor_a_character() {
    control(
        r#"
        use /std/{Str}

        def edge: Str = Str { bytes = 0x[0xED, 0x9F, 0x80] };

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[
        ("0x9F", "0xA0"),
    ])
    .by_elaborator_in("/edge", |error| matches!(error, curios_elab::Error::UndischargedBound { bound, reduct: Some(reduct), .. } if pinned(bound) == "/std/Str/Valid/Valid(0x[0xED, 0xA0, 0x80])" && pinned(&reduct.shown) == "/sys/Bool/False"));
    control(
        r#"
        use /std/{Char}

        def edge: Char = Char { code = 0xD7FF };

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[
        ("0xD7FF", "0xD800"),
    ])
    .by_elaborator_in("/edge", |error| matches!(error, curios_elab::Error::UndischargedBound { bound, reduct: Some(reduct), .. } if pinned(bound) == "/std/Char/Valid/Valid(55296)" && pinned(&reduct.shown) == "/sys/Bool/False"));
}

// The certifier's half of `a_surrogate_is_neither_text_nor_a_character`: the certifier reads no privacy and discharges nothing, so a value built past the elaborator is held by the field its literal states alone. `c` is elaborated at `A`, whose validity reduces to `True`, and its code is rewritten to the surrogate `U+D800` with the elaborated proof kept, which the field then states at `Valid(55296)`, reducing to `False`.
#[test]
fn a_surrogate_character_built_past_the_elaborator_is_refused_by_its_hidden_field() {
    let source = r#"
        use /std/{Char}

        pub def c: Char = Char { code = 65 };

        /std/print("A")
        "#;
    let entrypoint = source.parse::<Entrypoint>().expect("the subject parses");
    let mut program = typecheck_with_prelude(&Judging::default(), &entrypoint, &RootSource::none())
        .expect("the subject elaborates")
        .program;
    assert_eq!(
        recheck_with_prelude(&program, &Judging::default()),
        Vec::new(),
        "the certifier accepts `c` at `A`"
    );
    let name = Global::Authored(Qualifier::from(["c"]));
    let mut forged = 0;
    for item in program.definitions.items.iter_mut() {
        let Item::Def(definition) = item else {
            continue;
        };
        if definition.name != name {
            continue;
        }
        let Subterm::Struct(literal) = &*definition.body else {
            panic!("`c` elaborates to a literal: {:?}", definition.body);
        };
        let mut literal = literal.clone();
        literal.fields[0] = Term::intrinsic(Intrinsic::Nat(Nat::new(0xD800usize)));
        definition.body = Term::from(Subterm::Struct(literal));
        forged += 1;
    }
    assert_eq!(forged, 1, "the subject declares `c` once");

    let verdicts = recheck_with_prelude(&program, &Judging::default());
    assert!(
        matches!(
            verdicts.as_slice(),
            [Refusal { name: Some(refused), error: curios_cert::Error::Mismatch { .. } }] if *refused == name
        ),
        "the certifier refuses the forged `c` alone, as a mismatch: {verdicts:?}"
    );
}

// A match and a projection force what they read, so where a fold answers a recursive call — its step returning the accumulator, its initial value the call — both checkers force the call before reading it: `f(1)` is `7`, `c3`'s type is `Bool`, `S` is `Bool` and `p`'s instance is `True`. Read at the fold's unforced answer, `f`'s step stands neutral and `y` is refused by both checkers, and the elaborator and the certifier part on `c3` and `s`. `curios_cert`'s `recheck::closed_computation_tests` puts the module to the certifier under this name.
#[test]
fn a_match_or_a_projection_forces_the_call_a_fold_answers() {
    assert_eq!(
        run(r#"
            use /std/{Nat, List, Bool}
            use /std/Bool/{True, Holds}

            pub def f(n: Nat) -> Nat => match n | 0 => 0 | k + 1 => match List/fold([5], f(k), (_: Nat, b: Nat) => b) | 0 => 7 | _ => 9 end end;
            pub def y: Holds(f(1) == 7) = True/qed();

            pub def member(n: Nat) -> Nat => match n | 0 => 0 | k + 1 => member(k) end;
            pub def c3: match List/fold([5], member(3), (_: Nat, b: Nat) => b) | 0 => Bool | _ => Nat end = true;
            pub def S: match List/fold([5], member(3), (_: Nat, b: Nat) => b) | 0 => Type | _ => Type end = Bool;
            pub def s: S = true;

            pub def pair(n: Nat) -> {Nat, Nat} => match n | 0 => (0, 1) | k + 1 => pair(k) end;
            pub def p: Holds(List/fold([5], pair(3), (_: Nat, b: {Nat, Nat}) => b).0 == 0) = True/qed();

            /std/print("ok")
            "#),
        b"ok"
    );
}

// Two byte runs are apart by their lengths only where those lengths differ: behind the byte they share, `0x[1, d]` against `0x[1]` faces a byte with the end, and against `0x[1, 2]` it is one value at `d = 2`, so the fold of `!=` stays stuck on that byte and `qed` does not inhabit it, where `forged` would be `False`. `curios_cert`'s `recheck::intrinsic_tests` puts the module to the certifier under this name. The control's literal run is one byte long, which no two bytes meet.
#[test]
fn byte_runs_of_one_length_are_not_apart_by_their_lengths() {
    control(
        r#"
        use /std/{Byte}
        use /std/Bool/{True, False, Holds}

        pub def apart(d: Byte) -> Holds(0x[1, d] != 0x[1]) => True/qed();

        let forged = apart;

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[
        ("0x[1])", "0x[1, 2])"),
        ("let forged = apart;", "def forged: False = apart(2);"),
    ])
    .by_elaborator_in("/apart", |error| {
        matches!(error, curios_elab::Error::TypeMismatch { .. })
    });
}
