//! UTF-8 validity, decoding, and the automaton that certifies a slice.

use {crate::test_support::*, curios_common::fill};

#[test]
fn slice_proof_aligns_with_byte_walk() {
    // A relevant byte walk (`to_lead_bytes`) and a proof walk mirroring it (`to_lead_proof : Valid(to_lead_bytes(s, b))`), over a local inductive validity family. The proof peels the derivation while the byte function reduces in lockstep, which rests on the `Bytes` eliminator decoding a *symbolic* cons: the `cont`/`bad` arms reduce `to_lead_bytes(cont, 0x[c, ..t])` to `to_lead_bytes(step(c, cont), t)`, matching the recursive proof's index.
    let source = r#"
        use /std/{Byte, Bytes, Nat, Bool, Io, Try, Proc}

        let in_range(c : Nat, lo : Nat, hi : Nat) -> Bool =>
            match Nat/ge(c, lo)
            | true => Nat/le(c, hi)
            | false => false
            end;

        induct Scan : Type
        | lead()
        | cont(Nat, Nat, Nat)
        | bad()
        end

        let classify(c : Nat) -> Scan =>
            match in_range(c, 0, 127)
            | true => Scan/lead()
            | false =>
                match in_range(c, 194, 223)
                | true => Scan/cont(1, 128, 191)
                | false => Scan/bad()
                end
            end;

        let step(c : Nat, s : Scan) -> Scan =>
            match s
            | bad() => Scan/bad()
            | cont(rem, lo, hi) =>
                match in_range(c, lo, hi)
                | false => Scan/bad()
                | true =>
                    match Nat/eql(rem, 1)
                    | true => Scan/lead()
                    | false => Scan/cont(Nat/sub(rem, 1), 128, 191)
                    end
                end
            | lead() => classify(c)
            end;

        induct Utf8 : (s : Scan, b : Bytes) -> Type
        | stop() : (Scan/lead(), 0x[])
        | more(c : Byte, st : Scan, t : Bytes, rest : Utf8(step(Byte/to_nat(c), st), t))
            : (st, 0x[c, ..t])
        end

        let Valid(b : Bytes) -> Type => Utf8(Scan/lead(), b);

        let to_lead_bytes(s : Scan, b : Bytes) -> Bytes =>
            match s
            | lead() => b
            | cont(rem, lo, hi) =>
                match b
                | 0x[] => 0x[]
                | 0x[h, ..t] => to_lead_bytes(step(/std/Byte/to_nat(h), Scan/cont(rem, lo, hi)), t)
                end
            | bad() =>
                match b
                | 0x[] => 0x[]
                | 0x[h, ..t] => to_lead_bytes(step(/std/Byte/to_nat(h), Scan/bad()), t)
                end
            end;

        let to_lead_proof(s : Scan, b : Bytes, d : Utf8(s, b)) -> Valid(to_lead_bytes(s, b)) =>
            match s
            | lead() => d
            | cont(rem, lo, hi) =>
                match d
                | more(c, st, t, rest) => to_lead_proof(step(Byte/to_nat(c), st), t, rest)
                end
            | bad() =>
                match d
                | more(c, st, t, rest) => to_lead_proof(step(Byte/to_nat(c), st), t, rest)
                end
            end;
        let entry() -> /std/Io({}) =>
            let _ = Try/run(Io/write(Proc/stdout, 0x[0x6F, 0x6B]))!;
            /std/Io/pure(());
        entry()
        "#;
    assert_eq!(run(source), b"ok");
}

// The UTF-8 decode lemmas and the order lemmas the proofs the elaborator writes for them apply. Their bodies are checked when the prelude is built; naming them here pins that each is still exported under its name. `count_scalars`/`decode_head` are the cursor-free decode core: `count_scalars` is the codepoint count `len` is built on, and `decode_head` walks the bytes its decided validity says follow the head, each continuation byte's range check being `step`'s own guard, and ends the character at a scalar value because the lead byte's range can only end at one — which the elaborator proves byte by byte from the range checks in scope, reading each through `of_in_range`, scaling with `mul_mono_r` and summing with `add`.
#[test]
fn decode_lemmas_type_check() {
    let source = r#"
        use /std/{Str, Nat, Io}
        let lemmas = (Str/Valid/from_bad, Nat/le/add, Nat/le/mul_mono_r, Nat/le/of_in_range,
            Str/utf8/count_scalars, Str/Valid/decode_head);
        /std/print("ok")
        "#;

    assert_eq!(run(source), b"ok");
}

#[test]
fn char_to_utf8_matches_rust_across_widths_and_boundaries() {
    let scalars = [
        0x0, 0x7f, 0x80, 0x3bb, 0x7ff, 0x800, 0xd7ff, 0xe000, 0xffff, 0x10000, 0x1f600, 0x10ffff,
    ];
    let source = r#"
        use /std/{Char, Nat, Bytes, Option, List, Io, Try, Proc}
        let encode(n : Nat) -> Bytes =>
            Char/to_utf8(Option/unwrap_or(Char/try_of_nat(n), '?'));
        let entry() -> /std/Io({}) =>
            let _ = Try/run(Io/write(Proc/stdout, Bytes/flatten(List/map(
                [0, 0x7F, 0x80, 0x3BB, 0x7FF, 0x800, 0xD7FF, 0xE000, 0xFFFF,
                 0x10000, 0x1F600, 0x10FFFF], encode))))!;
            /std/Io/pure(());
        entry()
        "#;

    let expected = scalars
        .into_iter()
        .flat_map(|scalar| {
            char::from_u32(scalar)
                .expect("test scalar")
                .to_string()
                .into_bytes()
        })
        .collect::<Vec<_>>();
    assert_eq!(run(source), expected);
}

#[test]
fn utf8_inductive_spike() {
    // A state-indexed inductive relation over a native `Bytes` index, whose cons target `0x[c, ..t]` lowers to `concat(append(0x[], c), t)`. `seq` is induction on the derivation, and its arms close only if the free-monoid laws hold *definitionally* — `concat(0x[], b) ≡ b` in the `stop` arm and `concat(concat(single c, t), b) ≡ concat(single c, concat(t, b))` in the `more` arm — so this pins those laws, and that inverting a cons index does not block the proof. `step` is a stub; `concat_closed_holds_for_the_real_automaton` repeats the proof over a full automaton.
    let source = r#"
        use /std/{Str, Nat, Bytes, Io, Byte}

        induct Scan : Type
        | lead()
        | cont()
        | bad()
        end

        let step(c : Nat, s : Scan) -> Scan =>
            match s
            | lead() => match Nat/lt(c, 128) | true => Scan/lead() | false => Scan/cont() end
            | cont() => Scan/lead()
            | bad() => Scan/bad()
            end;

        induct Utf8 : (s : Scan, b : Bytes) -> Type
        | stop() : (Scan/lead(), 0x[])
        | more(c : Nat, st : Scan, t : Bytes, rest : Utf8(step(c, st), t))
            : (st, 0x[Byte/of_nat(c % 256), ..t])
        end

        let seq(@s : Scan, @a : Bytes, @b : Bytes, va : Utf8(s, a), vb : Utf8(Scan/lead(), b))
            -> Utf8(s, 0x[..a, ..b]) =>
            match va
            | stop() => vb
            | more(c, st, t, rest) => Utf8/more(c, st, 0x[..t, ..b], seq(rest, vb))
            end;
        let main() -> /std/Io({}) =>
            let _ = /std/print("ok")!;
            /std/Io/pure(());
        main()
        "#;
    assert_eq!(run(source), b"ok");
}

#[test]
fn utf8_construction_spike() {
    // The constructing side: a derivation whose index is the input `Bytes` is built by native `Bytes` recursion. That needs the elimination's goal to be dependent — refining `b` to `0x[h, ..t]` in the cons arm, so the arm can return `All(0x[h, ..t])` from the recursive call's `All(t)`. `All` accepts everything, which isolates that requirement from any decision procedure; `utf8_of_bytes_checker_decides_and_builds_derivations` is the one that decides.
    let source = r#"
        use /std/{Str, Nat, Bytes, Io, Byte}

        induct All : (b : Bytes) -> Type
        | empty() : (0x[])
        | snoc(c : Nat, t : Bytes, rest : All(t)) : (0x[Byte/of_nat(c % 256), ..t])
        end

        let build(b : Bytes) -> All(b) =>
            match b
            | 0x[] => All/empty()
            | 0x[h, ..t] => All/snoc(/std/Byte/to_nat(h), t, build(t))
            end;
        let entry() -> /std/Io({}) =>
            let _ = /std/print("ok")!;
            /std/Io/pure(());
        entry()
        "#;
    assert_eq!(run(source), b"ok");
}

#[test]
fn concat_closed_holds_for_the_real_automaton() {
    // `seq` over a full, range-checking UTF-8 `Scan`/`classify`/`step` automaton, where `utf8_inductive_spike` uses a stub. `seq` threads `step(c, s)` without inspecting it, so the real automaton changes nothing in the proof: both arms still close by the definitional free-monoid laws (`concat(0x[], b) ≡ b` and associativity). `concat_closed` is the result: `Valid(a) -> Valid(b) -> Valid(0x[..a, ..b])`.
    let source = r#"
        use /std/{Str, Nat, Byte, Bytes, Bool, Io}

        let in_range(c : Nat, lo : Nat, hi : Nat) -> Bool =>
            match Nat/ge(c, lo)
            | true => Nat/le(c, hi)
            | false => false
            end;

        induct Scan : Type
        | lead()
        | cont(Nat, Nat, Nat)
        | bad()
        end

        let classify(c : Nat) -> Scan =>
            match in_range(c, 0, 127)
            | true => Scan/lead()
            | false =>
                match in_range(c, 194, 223)
                | true => Scan/cont(1, 128, 191)
                | false =>
                    match in_range(c, 224, 239)
                    | true =>
                        let lo = match Nat/eql(c, 224) | true => 160 | false => 128 end;
                        let hi = match Nat/eql(c, 237) | true => 159 | false => 191 end;
                        Scan/cont(2, lo, hi)
                    | false =>
                        match in_range(c, 240, 244)
                        | true =>
                            let lo = match Nat/eql(c, 240) | true => 144 | false => 128 end;
                            let hi = match Nat/eql(c, 244) | true => 143 | false => 191 end;
                            Scan/cont(3, lo, hi)
                        | false => Scan/bad()
                        end
                    end
                end
            end;

        let step(c : Nat, s : Scan) -> Scan =>
            match s
            | bad() => Scan/bad()
            | cont(rem, lo, hi) =>
                match in_range(c, lo, hi)
                | false => Scan/bad()
                | true =>
                    match Nat/eql(rem, 1)
                    | true => Scan/lead()
                    | false => Scan/cont(Nat/sub(rem, 1), 128, 191)
                    end
                end
            | lead() => classify(c)
            end;

        induct Utf8 : (s : Scan, b : Bytes) -> Type
        | stop() : (Scan/lead(), 0x[])
        | more(c : Byte, st : Scan, t : Bytes, rest : Utf8(step(Byte/to_nat(c), st), t))
            : (st, 0x[c, ..t])
        end

        let Valid(b : Bytes) -> Type => Utf8(Scan/lead(), b);

        let seq(@s : Scan, @a : Bytes, @b : Bytes, va : Utf8(s, a), vb : Valid(b))
            -> Utf8(s, 0x[..a, ..b]) =>
            match va
            | stop() => vb
            | more(c, st, t, rest) => Utf8/more(c, st, 0x[..t, ..b], seq(rest, vb))
            end;

        let concat_closed(@a : Bytes, @b : Bytes, va : Valid(a), vb : Valid(b))
            -> Valid(0x[..a, ..b]) =>
            seq(va, vb);
        let entry() -> /std/Io({}) =>
            let _ = /std/print("ok")!;
            /std/Io/pure(());
        entry()
        "#;
    assert_eq!(run(source), b"ok");
}

#[test]
fn utf8_of_bytes_checker_decides_and_builds_derivations() {
    // A decision procedure that both decides validity at run time and builds a `Utf8` derivation in the `some` case. The checker threads a changing `Scan` state through a recursion on `b`, so `check(b)` is a function `(s) -> Option(Utf8(s, b))` that hands the state each step computes to the check of the tail, and `of_bytes_valid(b)` is `check(b)(lead)`. `decide` shows the automaton runs: "hi" (ASCII) is accepted and a lone `0x[0x80]` continuation byte is rejected, printing "yesno".
    let source = r#"
        use /std/{Str, Nat, Bytes, Bool, Option, Io, Try, Proc, Byte}

        let in_range(c : Nat, lo : Nat, hi : Nat) -> Bool =>
            match Nat/ge(c, lo)
            | true => Nat/le(c, hi)
            | false => false
            end;

        induct Scan : Type
        | lead()
        | cont(Nat, Nat, Nat)
        | bad()
        end

        let classify(c : Nat) -> Scan =>
            match in_range(c, 0, 127)
            | true => Scan/lead()
            | false =>
                match in_range(c, 194, 223)
                | true => Scan/cont(1, 128, 191)
                | false =>
                    match in_range(c, 224, 239)
                    | true =>
                        let lo = match Nat/eql(c, 224) | true => 160 | false => 128 end;
                        let hi = match Nat/eql(c, 237) | true => 159 | false => 191 end;
                        Scan/cont(2, lo, hi)
                    | false =>
                        match in_range(c, 240, 244)
                        | true =>
                            let lo = match Nat/eql(c, 240) | true => 144 | false => 128 end;
                            let hi = match Nat/eql(c, 244) | true => 143 | false => 191 end;
                            Scan/cont(3, lo, hi)
                        | false => Scan/bad()
                        end
                    end
                end
            end;

        let step(c : Nat, s : Scan) -> Scan =>
            match s
            | bad() => Scan/bad()
            | cont(rem, lo, hi) =>
                match in_range(c, lo, hi)
                | false => Scan/bad()
                | true =>
                    match Nat/eql(rem, 1)
                    | true => Scan/lead()
                    | false => Scan/cont(Nat/sub(rem, 1), 128, 191)
                    end
                end
            | lead() => classify(c)
            end;

        induct Utf8 : (s : Scan, b : Bytes) -> Type
        | stop() : (Scan/lead(), 0x[])
        | more(c : Nat, st : Scan, t : Bytes, rest : Utf8(step(c, st), t))
            : (st, 0x[Byte/of_nat(c % 256), ..t])
        end

        let Valid(b : Bytes) -> Type => Utf8(Scan/lead(), b);

        let check(b : Bytes) -> ((s : Scan) -> Option(Utf8(s, b))) =>
            match b
            | 0x[] => (s) =>
                match s
                | lead() => Option/some(Utf8/stop())
                | cont(rem, lo, hi) => Option/none()
                | bad() => Option/none()
                end
            | 0x[h, ..t] => (s) =>
                match check(t)(step(/std/Byte/to_nat(h), s))
                | some(rest) => Option/some(Utf8/more(/std/Byte/to_nat(h), s, t, rest))
                | none() => Option/none()
                end
            end;

        let of_bytes_valid(b : Bytes) -> Option(Valid(b)) =>
            check(b)(Scan/lead());

        let decide(b : Bytes) -> Bytes =>
            match of_bytes_valid(b)
            | some(_) => Str/to_bytes("yes")
            | none() => Str/to_bytes("no")
            end;
        let entry() -> /std/Io({}) =>
            let _ = Try/run(Io/write(Proc/stdout, 0x[..decide(0x[0x68, 0x69]), ..decide(0x[0x80])]))!;
            /std/Io/pure(());
        entry()
        "#;
    assert_eq!(run(source), b"yesno");
}

#[test]
fn decimal_is_ascii_carries_its_proof() {
    // A producer yields a `Valid` value with no bridge lemma and no `Nat` comparison arithmetic: `digit` emits each decimal digit as a concrete byte literal per branch, so `step(byte, lead)` *reduces* to `lead` and the per-digit proof is `refl`. `single` wraps one ASCII byte into a `Valid` by `subst` over that proof, and `decimal` recurses, combining the high digits with the low one through `concat_closed`. `decimal` returns the dependent pair `{ b : Bytes, v : Valid(b) }`, which is what `decimal_is_ascii` states. At run time `decimal(255).b` prints "255", so the bytes are real digits.
    let source = r#"
        use /std/{Str, Nat, Bytes, Bool, Eq, Io, Try, Proc, Byte}

        let in_range(c : Nat, lo : Nat, hi : Nat) -> Bool =>
            match Nat/ge(c, lo)
            | true => Nat/le(c, hi)
            | false => false
            end;

        induct Scan : Type
        | lead()
        | cont(Nat, Nat, Nat)
        | bad()
        end

        let classify(c : Nat) -> Scan =>
            match in_range(c, 0, 127)
            | true => Scan/lead()
            | false =>
                match in_range(c, 194, 223)
                | true => Scan/cont(1, 128, 191)
                | false =>
                    match in_range(c, 224, 239)
                    | true =>
                        let lo = match Nat/eql(c, 224) | true => 160 | false => 128 end;
                        let hi = match Nat/eql(c, 237) | true => 159 | false => 191 end;
                        Scan/cont(2, lo, hi)
                    | false =>
                        match in_range(c, 240, 244)
                        | true =>
                            let lo = match Nat/eql(c, 240) | true => 144 | false => 128 end;
                            let hi = match Nat/eql(c, 244) | true => 143 | false => 191 end;
                            Scan/cont(3, lo, hi)
                        | false => Scan/bad()
                        end
                    end
                end
            end;

        let step(c : Nat, s : Scan) -> Scan =>
            match s
            | bad() => Scan/bad()
            | cont(rem, lo, hi) =>
                match in_range(c, lo, hi)
                | false => Scan/bad()
                | true =>
                    match Nat/eql(rem, 1)
                    | true => Scan/lead()
                    | false => Scan/cont(Nat/sub(rem, 1), 128, 191)
                    end
                end
            | lead() => classify(c)
            end;

        induct Utf8 : (s : Scan, b : Bytes) -> Type
        | stop() : (Scan/lead(), 0x[])
        | more(c : Nat, st : Scan, t : Bytes, rest : Utf8(step(c, st), t))
            : (st, 0x[Byte/of_nat(c % 256), ..t])
        end

        let Valid(b : Bytes) -> Type => Utf8(Scan/lead(), b);

        let seq(@s : Scan, @a : Bytes, @b : Bytes, va : Utf8(s, a), vb : Valid(b))
            -> Utf8(s, 0x[..a, ..b]) =>
            match va
            | stop() => vb
            | more(c, st, t, rest) => Utf8/more(c, st, 0x[..t, ..b], seq(rest, vb))
            end;

        let concat_closed(@a : Bytes, @b : Bytes, va : Valid(a), vb : Valid(b))
            -> Valid(0x[..a, ..b]) =>
            seq(va, vb);

        let single(c : Nat, ok : Eq()(step(c, Scan/lead()), Scan/lead()))
            -> Valid(0x[Byte/of_nat(c % 256)]) =>
            let r : Utf8(step(c, Scan/lead()), 0x[]) =
                Eq/subst((sc) => Utf8(sc, 0x[]), Eq/sym(ok), Utf8/stop());
            Utf8/more(c, Scan/lead(), 0x[], r);

        let digit(d : Nat) -> { c : Nat, ok : Eq()(step(c, Scan/lead()), Scan/lead()) } =>
            match Nat/eql(d, 0) | true => (48, Eq/refl()) | false =>
            match Nat/eql(d, 1) | true => (49, Eq/refl()) | false =>
            match Nat/eql(d, 2) | true => (50, Eq/refl()) | false =>
            match Nat/eql(d, 3) | true => (51, Eq/refl()) | false =>
            match Nat/eql(d, 4) | true => (52, Eq/refl()) | false =>
            match Nat/eql(d, 5) | true => (53, Eq/refl()) | false =>
            match Nat/eql(d, 6) | true => (54, Eq/refl()) | false =>
            match Nat/eql(d, 7) | true => (55, Eq/refl()) | false =>
            match Nat/eql(d, 8) | true => (56, Eq/refl()) | false =>
            match Nat/eql(d, 9) | true => (57, Eq/refl()) | false =>
            (48, Eq/refl())
            end end end end end end end end end end;

        let single_digit(d : Nat) -> { b : Bytes, v : Valid(b) } =>
            let g = digit(d);
            (0x[Byte/of_nat(g.c % 256)], single(g.c, g.ok));

        let decimal(n : Nat) -> { b : Bytes, v : Valid(b) } =>
            match Nat/lt(n, 10)
            | true => single_digit(n)
            | false =>
                let hi = decimal(Nat/div(n, 10));
                let lo = single_digit(Nat/rem(n, 10));
                (0x[..hi.b, ..lo.b], concat_closed(@hi.b, @lo.b, hi.v, lo.v))
            end;

        let decimal_is_ascii(n : Nat) -> Valid(decimal(n).b) =>
            decimal(n).v;
        let entry() -> /std/Io({}) =>
            let _ = Try/run(Io/write(Proc/stdout, decimal(255).b))!;
            /std/Io/pure(());
        entry()
        "#;
    assert_eq!(run(source), b"255");
}

#[test]
fn slice_closed_peels_codepoints() {
    // Codepoint slicing preserves validity without byte-offset reasoning: the derivation is walked one codepoint at a time, a `more`-run from `lead` back to `lead`. `take_to_lead` walks from any state to the next `lead` boundary, returning the consumed fragment with its derivation `midd : Utf8(s, mid)` and the valid remainder `tv : Valid(tail)`; `take1` and `drop1` split off the first codepoint, and `slice` iterates them, reassembling through `concat_closed`. The `bad` state never reaches `lead`, but its arm still elaborates at a general index: its `stop` is pruned, and valid input never reaches it.
    let source = r#"
        use /std/{Str, Nat, Byte, Bytes, Bool, Io}

        let in_range(c : Nat, lo : Nat, hi : Nat) -> Bool =>
            match Nat/ge(c, lo)
            | true => Nat/le(c, hi)
            | false => false
            end;

        induct Scan : Type
        | lead()
        | cont(Nat, Nat, Nat)
        | bad()
        end

        let classify(c : Nat) -> Scan =>
            match in_range(c, 0, 127)
            | true => Scan/lead()
            | false =>
                match in_range(c, 194, 223)
                | true => Scan/cont(1, 128, 191)
                | false =>
                    match in_range(c, 224, 239)
                    | true => Scan/cont(2, 128, 191)
                    | false =>
                        match in_range(c, 240, 244)
                        | true => Scan/cont(3, 128, 191)
                        | false => Scan/bad()
                        end
                    end
                end
            end;

        let step(c : Nat, s : Scan) -> Scan =>
            match s
            | bad() => Scan/bad()
            | cont(rem, lo, hi) =>
                match in_range(c, lo, hi)
                | false => Scan/bad()
                | true =>
                    match Nat/eql(rem, 1)
                    | true => Scan/lead()
                    | false => Scan/cont(Nat/sub(rem, 1), 128, 191)
                    end
                end
            | lead() => classify(c)
            end;

        induct Utf8 : (s : Scan, b : Bytes) -> Type
        | stop() : (Scan/lead(), 0x[])
        | more(c : Byte, st : Scan, t : Bytes, rest : Utf8(step(Byte/to_nat(c), st), t))
            : (st, 0x[c, ..t])
        end

        let Valid(b : Bytes) -> Type => Utf8(Scan/lead(), b);

        let seq(@s : Scan, @a : Bytes, @b : Bytes, va : Utf8(s, a), vb : Valid(b))
            -> Utf8(s, 0x[..a, ..b]) =>
            match va
            | stop() => vb
            | more(c, st, t, rest) => Utf8/more(c, st, 0x[..t, ..b], seq(rest, vb))
            end;

        let concat_closed(@a : Bytes, @b : Bytes, va : Valid(a), vb : Valid(b))
            -> Valid(0x[..a, ..b]) =>
            seq(va, vb);

        let take_to_lead(@s : Scan, @b : Bytes, d : Utf8(s, b))
            -> { mid : Bytes, tail : Bytes, midd : Utf8(s, mid), tv : Valid(tail) } =>
            match s
            | lead() => (0x[], b, Utf8/stop(), d)
            | cont(rem, lo, hi) =>
                match d
                | more(c, st, t, rest) =>
                    let w = take_to_lead(rest);
                    (0x[c, ..w.mid], w.tail,
                     Utf8/more(c, st, w.mid, w.midd), w.tv)
                end
            | bad() =>
                match d
                | more(c, st, t, rest) =>
                    let w = take_to_lead(rest);
                    (0x[c, ..w.mid], w.tail,
                     Utf8/more(c, st, w.mid, w.midd), w.tv)
                end
            end;

        let take1(@b : Bytes, d : Valid(b)) -> { cp : Bytes, v : Valid(cp) } =>
            match d
            | stop() => (0x[], Utf8/stop())
            | more(c, st, t, rest) =>
                let w = take_to_lead(rest);
                (0x[c, ..w.mid], Utf8/more(c, st, w.mid, w.midd))
            end;

        let drop1(@b : Bytes, d : Valid(b)) -> { rest : Bytes, v : Valid(rest) } =>
            match d
            | stop() => (0x[], Utf8/stop())
            | more(c, st, t, rest) =>
                let w = take_to_lead(rest);
                (w.tail, w.tv)
            end;

        let drop_n(n : Nat, @b : Bytes, d : Valid(b)) -> { r : Bytes, v : Valid(r) } =>
            match Nat/eql(n, 0)
            | true => (b, d)
            | false =>
                let w = drop1(d);
                drop_n(Nat/sub(n, 1), @w.rest, w.v)
            end;

        let take_n(n : Nat, @b : Bytes, d : Valid(b)) -> { r : Bytes, v : Valid(r) } =>
            match Nat/eql(n, 0)
            | true => (0x[], Utf8/stop())
            | false =>
                let hd = take1(d);
                let tl = drop1(d);
                let tn = take_n(Nat/sub(n, 1), @tl.rest, tl.v);
                (0x[..hd.cp, ..tn.r], concat_closed(@hd.cp, @tn.r, hd.v, tn.v))
            end;

        let slice(@b : Bytes, d : Valid(b), x : Nat, n : Nat) -> { r : Bytes, v : Valid(r) } =>
            let dropped = drop_n(x, d);
            take_n(n, @dropped.r, dropped.v);
        let entry() -> /std/Io({}) =>
            let _ = /std/print("ok")!;
            /std/Io/pure(());
        entry()
        "#;
    assert_eq!(run(source), b"ok");
}

/// Where `Str/try_of_bytes` says text stops is where Rust says it does: its failure is `Utf8Error::valid_up_to`, the length of the longest prefix that is valid text. Each ill-formed shape — a truncated sequence, an overlong one of two bytes and of three, a surrogate, a value past `U+10FFFF` and a stray continuation byte — stands at the start, between two characters and at the end, after a character of two bytes; two more cut a four-byte character short and run one byte past it.
#[test]
fn try_of_bytes_stops_where_rust_says_valid_text_ends() {
    let shapes: [&[u8]; 6] = [
        &[0xE2, 0x82],
        &[0xC0, 0xAF],
        &[0xE0, 0x80, 0x80],
        &[0xED, 0xA0, 0x80],
        &[0xF4, 0x90, 0x80, 0x80],
        &[0x80],
    ];
    let cases = shapes
        .iter()
        .flat_map(|shape| {
            [
                shape.to_vec(),
                [b"a", *shape, b"b"].concat(),
                [&[0xC3, 0xA9, b'b'], *shape].concat(),
            ]
        })
        .chain([
            vec![b'a', 0xF0, 0x9F, 0x98, b'b'],
            vec![0xF0, 0x9F, 0x98, 0x80, 0x80],
            vec![b'a', 0xC3, 0xA9],
        ])
        .collect::<Vec<_>>();

    let literals = cases
        .iter()
        .map(|case| {
            let bytes = case
                .iter()
                .map(|byte| format!("0x{byte:02X}"))
                .collect::<Vec<_>>()
                .join(", ");
            format!("0x[{bytes}]")
        })
        .collect::<Vec<_>>()
        .join(", ");
    let source = fill!(
        r#"
        use /std/{Str, Nat, Bytes, List}
        let stops(bytes : Bytes) -> Str =>
            match Str/try_of_bytes(bytes) | success(_) => "text" | failure(at) => Nat/to_str(at) end;
        /std/print(Str/join(List/map([${literals}], stops), ","))
        "#,
        literals
    );

    let expected = cases
        .iter()
        .map(|case| match std::str::from_utf8(case) {
            Ok(_) => "text".to_string(),
            Err(error) => error.valid_up_to().to_string(),
        })
        .collect::<Vec<_>>()
        .join(",");
    assert_eq!(String::from_utf8(run(&source)).unwrap(), expected);
}
