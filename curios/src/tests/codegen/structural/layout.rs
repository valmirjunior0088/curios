//! What a value is stored and read at: boxed payloads, immediates, destination carriers, and the type a slot carries.

use {crate::test_support::*, curios_common::fill};

/// Whether `function` reads a field of a nominal row that `field` accepts, by the name the printer gives it.
fn reads_row(function: &Function<'_>, field: impl Fn(&str) -> bool) -> bool {
    function
        .body
        .lines()
        .filter_map(|line| line.trim().strip_prefix("struct.get $row/"))
        .filter_map(|read| read.split_whitespace().nth(1))
        .any(field)
}

/// The tree's payloads stay `(ref null any)` in its row, which is what makes the representation analysis's locals-only scope *observable* rather than merely intended: it reaches locals and block parameters, never a heap layout, because a field is a contract between an allocation site and every reader of it rather than one function's private decision. A row's typed slots are explication's decision, made from the recorded shape, and here it types the tag alone; a scalar payload appearing here means the analysis's scope leaked.
#[test]
fn trees_constructor_payloads_stay_boxed() {
    let wat = wat(TREES);

    let declaration = row_declaration(&wat, "Tree");
    // A node's number and its two subtrees, which a leaf's number shares a slot of.
    let payloads = declaration.matches("(field $").count() - 1;
    assert!(
        declaration.contains("(field $0 i32)")
            && payloads == 3
            && declaration.matches("(ref null any)").count() == payloads,
        "the tree's payloads are uniformly boxed beside its tag: {declaration}"
    );
}

/// The leaf constructor rides its payload — the immediate encoding. `build`'s leaf arm returns the payload with no allocation, so its body holds exactly one construction (the node's), and `sum` discriminates leaf from node with `ref.test (ref i31)` in place of a tag read — with only one boxed constructor the tag is never read, so no read of the row's first field survives in `sum`.
#[test]
fn trees_leaf_rides_its_payload() {
    let wat = wat(TREES);
    let functions = functions(&wat);

    let sum = function_with(&functions, "1000003");
    assert!(
        sum.body.contains("ref.test (ref i31)"),
        "sum dispatches on the value's kind: {}",
        sum.body
    );
    assert!(
        reads_row(sum, |field| field != "$0") && !reads_row(sum, |field| field == "$0"),
        "sum reads the node's payloads and never its tag: {}",
        sum.body
    );

    // The program's own: a function of the standard library the module links may recurse twice as well.
    let build = functions
        .iter()
        .filter(|f| f.name.starts_with("$func/") && !f.name.contains("$/std/"))
        .filter(|f| !f.body.contains("1000003"))
        .find(|f| f.self_calls() >= 2)
        .expect("build recurses directly on both subtrees");
    assert_eq!(
        build.body.matches("struct.new").count(),
        1,
        "build allocates the node and nothing else: {}",
        build.body
    );
}

/// A returned constructor is handed back as its fields rather than as a heap tuple, so nothing allocates it and nothing takes it apart.
///
/// The fixture is the intersection the return protocol exists for: too many call sites to contify, too large to inline, and a construction no caller can see — every exclusion that would otherwise let the tuple survive; the assertion is that the callee both declares several results and allocates nothing to fill them.
///
/// The premise is checked before the claim, because it is the half that decays: "too large to inline" is a statement about a constant that may move, and the two exclusions around it are structural. A fixture that has quietly lost its premise asserts nothing while still passing, so the distinctness check earns its place ahead of the test's actual subject.
#[test]
fn a_returned_constructor_is_delivered_as_its_fields() {
    let wat = wat(SPLIT_RETURN);
    let functions = functions(&wat);
    // Located by their own arithmetic rather than by name, which is not stable across the passes this exercises. The callers are expected to fold into the entry, being single-site; what must not happen is the callee folding in with them.
    let advance = function_with(&functions, "20011");
    for caller in ["30011", "40009"] {
        let home = functions
            .iter()
            .find(|function| function.body.contains(caller))
            .unwrap_or_else(|| panic!("a caller keeps its own modulus somewhere: {caller}"));
        assert_ne!(
            advance.name, home.name,
            "the callee must stay a function distinct from its callers, or there is no returned construction to deliver",
        );
    }

    // The four slots are the tag and three remainders a literal modulus bounds, so each is a word, and the representation hands every one back in a register.
    assert!(
        advance.body.contains("(result i32 i32 i32 i32)"),
        "the callee must return the class's four slots, each a word: {}",
        advance.name,
    );
    assert!(
        !advance.body.contains("struct.new") && !advance.body.contains("array.new"),
        "nothing may be allocated to carry a result that is now handed back in registers: {}",
        advance.name,
    );
}

/// A variant-width filler is built at the carrier its destination slot is held at, not at the filler's own.
///
/// Unreadness does not justify a filler — "a read at that index is reachable only where the discriminant says a wider constructor travelled" — because `Context::jump_instrs` coerces *every* edge argument to the destination parameter's carrier before the tag is examined: a literal `Nat(0)` standing in a raw `Flt` slot would reach a `ref.cast (ref $flt)` over an `i31` and trap, on the `none` edge, for a value nothing would read.
///
/// The premise is asserted before the claim, and it is the half that decays: a pass that stopped raising this parameter to a register, or stopped splitting the variant at all, would leave a fixture that passes while measuring nothing. `f64.const 0` in the loop is the filler — the fixture's own float constants are `0.25`, `1.5` and `2`, none of them zero — so its presence says both that the split fired and that the slot is raw.
///
/// **Positive control.** The filler on the `none` edge is the one explication pads `Option`'s row with, through `Module::pad`. Guessing `Atom::Literal(Literal::Nat(Natural::zero()))` in its reference arm makes this fixture fail at its premise: the edge carries an `i31`, and no `f64.const 0` is emitted.
#[test]
fn a_variant_filler_is_built_at_its_destination_carrier() {
    let wat = wat(VARIANT_FILLER);
    assert!(
        wat.contains("f64.const 0\n"),
        "the premise: a filler must reach a register-held `Flt` slot, or this fixture measures nothing",
    );

    let args = ["prog", "a", "b", "c"];
    assert_eq!(
        run_raw(VARIANT_FILLER, &args),
        b"+4".to_vec(),
        "the `none` edge must carry a filler the destination can hold, rather than one it casts and traps on",
    );
}

/// Two constructors that share a payload slot each hand it what they hold. The float is read under one tag only, so the payload stays the reference both can hand it and the error arrives as it was sent, where a register would cast it and trap.
#[test]
fn a_payload_two_constructors_share_carries_what_each_holds() {
    let args = ["prog", "a", "b", "c"];
    assert_eq!(
        run_raw(SHARED_PAYLOAD, &args),
        b"odd 5 | +8.5 | odd 7".to_vec(),
        "the `failure` edge must carry the error, and the `success` edge the float",
    );
}

/// A family of more constructors than a byte counts takes the arm of the constructor a value was built with, where the value is read back from a list and no pass knows it.
#[test]
fn a_family_of_three_hundred_constructors_takes_its_own_arms() {
    let constructors = (0..300)
        .map(|index| format!("| c{index}(Nat)\n"))
        .collect::<String>();
    let arms = (0..300)
        .map(|index| format!("| c{index}(v) => v + {}\n", index * 1000))
        .collect::<String>();
    let source = fill!(
        r#"
        use /std/{Nat, List, Str, Proc}

        induct Big: Type
        ${constructors}
        end

        def show(read: (Big) -> Nat, bigs: List(Big), acc: Str) -> Str =>
            match bigs
            | [] => acc
            | [big, ..rest] => show(read, rest, Str/concat(acc, Str/concat(" ", Nat/to_str(read(big)))))
            end;
        def walk(pick: (Nat) -> Big, k: Nat, acc: List(Big)) -> List(Big) =>
            match k
            | 0 => acc
            | m + 1 => walk(pick, m, [..acc, pick(m)])
            end;
        def entry() -> /std/Io({}) =>
            let taint = List/length(Proc/args()!);
            let pick(k: Nat) -> Big =>
                match k
                | 0 => Big/c299(7)
                | 1 => Big/c298(7)
                | 2 => Big/c256(7)
                | _ => Big/c255(7)
                end;
            let read(big: Big) -> Nat =>
                match big
                ${arms}
                end;
            /std/print(show(read, walk(pick, taint, []), ""));
        entry()
        "#,
        constructors,
        arms
    );
    let args = ["prog", "a", "b", "c"];
    assert_eq!(run_raw(&source, &args), b" 255007 256007 298007 299007");
}

/// A float a parser binds and answers after a later step is `success`'s payload beside the refusal `failure` carries, and the program compiles and reads it.
#[test]
fn a_parser_answers_a_float_it_bound_before_a_later_step() {
    let args = ["prog", "a", "b", "c"];
    assert_eq!(run_raw(PARSED_FLOAT, &args), b"+2".to_vec());
}

/// A name whose type a match computes holds a float on one branch and a string on the other, and each arrives as it was sent: the parameter they join in is a reference, since a register would cast the string before the branch that reads a float is taken.
#[test]
fn a_value_of_a_computed_type_carries_what_each_branch_holds() {
    let args = ["prog", "a", "b", "c"];
    assert_eq!(run_raw(COMPUTED_TYPE, &args), b"+9.5 | text 7".to_vec());
}

/// A recursion whose answer's type its parameter decides, a number it adds to at `true` and a text at `false`, answers each as it was built: a loop carrying the sum would hand the text to the addition.
#[test]
fn a_recursion_of_a_computed_type_answers_what_each_branch_builds() {
    let source = r#"
        use /std/{Str, Nat, Bool, List, Proc}
        def Held(b: Bool) -> Type =>
            match b | true => Nat | false => Str end;
        def count(b: Bool, n: Nat) -> Held(b) =>
            match b
            | false => Str/concat("text ", Nat/to_str(n))
            | true => match n | 0 => 10 | k + 1 => count(b, k) + 1 end
            end;
        def told(b: Bool, n: Nat) -> Str =>
            let v = count(b, n);
            let tell: (Held(b)) -> Str =
                match b
                | true => (x) => Nat/to_str(x)
                | false => (x) => x
                end;
            tell(v);
        def entry() -> /std/Io({}) =>
            let taint = List/length(Proc/args()!);
            /std/print(Str/join([told(taint % 2 == 0, taint + 2), told(taint % 2 == 1, taint + 3)], " | "));
        entry()
        "#;
    let args = ["prog", "a", "b", "c"];
    assert_eq!(run_raw(source, &args), b"16 | text 7".to_vec());
}

/// The same recursion where both answers are words: a truth value it conjoins at `true` and, at `false`, a constructor of a family that carries nothing, which is its number. The type is still one a match computes, so the recursion is left as written, where a loop carrying the conjunction would conjoin the constructor's number with it.
#[test]
fn a_recursion_of_a_computed_type_conjoins_no_constructors_number() {
    let source = r#"
        use /std/{Str, Nat, Bool, List, Proc}
        induct Colour: Type | red() | green() | blue() end
        def Held(b: Bool) -> Type =>
            match b | true => Bool | false => Colour end;
        def count(b: Bool, n: Nat) -> Held(b) =>
            match b
            | false => Colour/blue()
            | true => match n | 0 => true | k + 1 => count(b, k) && (k < 9) end
            end;
        def told(b: Bool, n: Nat) -> Str =>
            let v = count(b, n);
            let tell: (Held(b)) -> Str =
                match b
                | true => (x) => match x | true => "yes" | false => "no" end
                | false => (x) => match x | red() => "red" | green() => "green" | blue() => "blue" end
                end;
            tell(v);
        def entry() -> /std/Io({}) =>
            let taint = List/length(Proc/args()!);
            /std/print(Str/join([told(taint % 2 == 0, taint + 2), told(taint % 2 == 1, taint + 3)], " | "));
        entry()
        "#;
    let args = ["prog", "a", "b", "c"];
    assert_eq!(run_raw(source, &args), b"yes | blue".to_vec());
}

/// A loop over a text, entered from two arms of a match whose other arms hold no text: each opens the text on its own way into the loop, and the arm that holds nothing reads nothing, where one length read ahead of the match would be made of what that arm's slot holds.
#[test]
fn a_text_two_arms_walk_is_measured_in_those_arms_alone() {
    let source = r#"
        use /std/{Nat, Byte, Bytes, List, Proc}

        induct Event: Type
        | quiet()
        | pair(Nat, Nat)
        | word(Bytes)
        | shout(Bytes)
        end

        def next(k: Nat, s: Bytes) -> Event =>
            match k % 4
            | 0 => Event/quiet()
            | 1 => Event/word(s)
            | 2 => Event/shout(s)
            | _ => Event/pair(k, k * k)
            end;

        def walk(t: Bytes, a: Nat) -> Nat =>
            match t
            | 0x[] => a
            | 0x[h, ..r] => walk(r, (a * 31 + Byte/to_nat(h) * 7 + 5) % 65521)
            end;
        def score(event: Event, acc: Nat, k: Nat) -> Nat =>
            match event
            | quiet() => acc + 1
            | pair(x, y) => (x * 3 + y * 5 + acc * 7 + k) % 65521
            | word(t) => walk(t, acc)
            | shout(t) => walk(t, k)
            end;

        def go(k: Nat, s: Bytes, acc: Nat) -> Nat =>
            match k
            | 0 => acc
            | m + 1 => go(m, s, (score(next(m, s), acc, m) * 3 + score(next(m + 1, s), m, acc)) % 65521)
            end;

        def entry() -> /std/Io({}) =>
            let args = Proc/args()!;
            let s = match List/try_get(args, 0) | some(b) => b | none() => 0x[] end;
            /std/print(Nat/to_str(go(List/length(args) + 3, s, 0)));
        entry()
        "#;
    assert_eq!(run_raw(source, &["prog"]), b"28312".to_vec());
}

/// The raw, pre-Binaryen wasm validates and executes without Binaryen repairing control flow. `run_raw` Cranelift-compiles the raw bytes directly (validation, including control-flow well-formedness, happens there) and runs them; its output must match the ordinary Binaryen path for the same input.
#[test]
fn raw_wasm_validates_and_executes_without_binaryen() {
    for (label, source) in [
        ("lcg", LCG),
        ("trees", TREES),
        ("higher-order", HIGHER_ORDER),
        ("direct/escaping", DIRECT_ESCAPING),
        ("function-only", FUNCTION_ONLY),
        ("mutual-recursion", MUTUAL_RECURSION),
        ("split-return", SPLIT_RETURN),
        ("looped-pick", LOOPED_PICK),
        ("variant-filler", VARIANT_FILLER),
        ("float-literal-loop", FLOAT_LITERAL_LOOP),
        ("known-parameter-seed", KNOWN_PARAMETER_SEED),
        ("call-result-seed", CALL_RESULT_SEED),
        ("pair-step", PAIR_STEP),
        ("captured-float", CAPTURED_FLOAT),
        ("stated-seeds", STATED_SEEDS),
    ] {
        let args = ["prog", "a", "b", "c"];
        let [raw, optimized] = compiled_both(source).map(|compiled| run_with(&compiled, &args));
        assert!(!raw.is_empty(), "{label} raw module produced output");
        assert_eq!(
            raw, optimized,
            "{label} raw output must match the Binaryen-optimized output",
        );
    }
}

/// The `Immediate` family encoding's admission is pinned against the packed immediates: a family whose unary constructor holds a `Nat` — *always* an i31 — keeps the bare encoding and its `IsImmediate` dispatch, while the same family over `Bytes` stays `Tagged`, because a packed value is only *sometimes* immediate and a bare small `Bytes` beside boxed siblings would collide with the discrimination exactly when it boxes. `FieldShape::Opaque` for packed carriers is the invariant; this is its consequence, stated where a future widening would trip it.
#[test]
fn packed_unary_payload_declines_the_immediate_encoding() {
    let nat_family = r#"
        use /std/{Nat, List, Str, Proc}

        induct Gauge: Type
        | tiny(Nat)
        | pair(Nat, Nat)
        end

        def entry() -> /std/Io({}) =>
            let taint = List/length(Proc/args()!);
            let g = match taint | 0 => Gauge/tiny(7) | _ => Gauge/pair(taint, taint) end;
            match g
            | tiny(n) => /std/print(Str/concat(Nat/to_str(n), "\n"))
            | pair(a, b) => /std/print(Str/concat(Nat/to_str(a + b), "\n"))
            end;
        entry()
        "#;
    let bytes_family = r#"
        use /std/{Nat, List, Bytes, Str, Proc}

        induct Gauge: Type
        | tiny(Bytes)
        | pair(Nat, Nat)
        end

        def entry() -> /std/Io({}) =>
            let taint = List/length(Proc/args()!);
            let g = match taint | 0 => Gauge/tiny(0x[7]) | _ => Gauge/pair(taint, taint) end;
            match g
            | tiny(inner) => /std/print(Str/concat(Nat/to_str(Bytes/length(inner)), "\n"))
            | pair(a, b) => /std/print(Str/concat(Nat/to_str(a + b), "\n"))
            end;
        entry()
        "#;

    assert!(
        emits(&cps_optm_module(nat_family), |op| *op
            == curios_cps::Intrinsic::IsImmediate),
        "an always-immediate unary payload keeps the bare encoding"
    );
    let module = cps_optm_module(bytes_family);
    assert!(
        !emits(&module, |op| *op == curios_cps::Intrinsic::IsImmediate),
        "a sometimes-immediate packed payload declines it: {module}"
    );

    assert_eq!(run(nat_family), b"7\n");
    assert_eq!(run(bytes_family), b"1\n");
}

/// A two-way dispatch is a conditional branch, not a jump table.
///
/// Cases `{0, 1}` with nothing else reachable — every `Bool` match, and every exhaustive two-constructor tag — decide in one compare. A `br_table` is a bounds check, a `csel`, a dependent load and an indirect branch on the ISA lowerings in this pipeline's chain, and nothing below the emitter narrows it: Cranelift's aarch64 rule builds a `JTSequence` whatever the table's size, and Binaryen leaves a two-entry table alone.
///
/// Asserted on the fixture's own hot function rather than the module, since the prelude rides along and its wider families table legitimately. Both dispatches stay runtime-tainted so neither folds — a closed condition is decided at compile time and emits no dispatch at all.
#[test]
fn a_two_way_dispatch_is_a_branch_not_a_table() {
    let source = r#"
        use /std/{Nat, Bool, List, Str, Proc}

        induct Pair : Type
        | left(Nat)
        | right(Nat)
        end

        def decide(flag: Bool, n : Nat, acc : Nat) -> Nat =>
            match n
            | 0 => acc
            | m + 1 =>
                let chosen : Pair = match flag | true => Pair/left(m) | false => Pair/right(m) end;
                let folded = match chosen | left(x) => x + 65521 | right(x) => x + 65519 end;
                decide(flag, m, acc + folded)
            end;
        def entry() -> /std/Io({}) =>
            let taint = List/length(Proc/args()!);
            let flag : Bool = taint == 0;
            /std/print(Nat/to_str(decide(flag, taint + 3, 0) + decide(flag, taint + 4, 1)));
        entry()
        "#;

    let wat = wat(source);
    let functions = functions(&wat);
    let hot = function_with(&functions, "65521");

    assert!(
        !hot.body.contains("br_table"),
        "a two-way dispatch must branch rather than table: {}",
        hot.body
    );
}

/// An aggregate is read at its own final type — a variant family through its own row, a structural tuple through the roster.
///
/// A prefix subtype chain — `$tuple/4 <: $tuple/3 <: … <: $tuple/1` — would let one `ref.cast (ref $tuple/1)` read field 0 of any tuple whatever its arity, and would make the cast a *host call*: wasmtime's `is_subtype` short-circuits only when the target is final, so every cast to a prefix of a wider object would take the `is_subtype` libcall. Final types keep the short-circuit, and the reader finds a tuple's exact type by exhausting the roster instead; correctness does not rest on an object's arity being its construction's, which `curios-cps`'s field split makes false whenever a narrow tuple materialises at its region's width. A family is one final row at its own width, so a family read is a single exact cast with no roster to search — this fixture pins that half, and the `$tuple/` finality check below the other.
///
/// The programs final types move are exactly those whose hot loop reads a multi-constructor heap family, `chain` and `spines`, which makes the gain a class rather than a coincidence; `lcg` declares no variant at all, `trees`' leaf rides the i31 so its family never reads a tag and its one boxed constructor casts exactly, and `churn`'s hot loop is not a variant walk.
#[test]
fn a_tuple_is_read_at_its_own_final_type() {
    let source = r#"
        use /std/{Nat, List, Str, Proc}

        induct Chain : Type
        | stop()
        | link(Nat, Chain)
        end

        def total(c : Chain, acc : Nat) -> Nat =>
            match c
            | stop() => acc
            | link(v, rest) => total(rest, (acc + v) % 999983)
            end;
        def build(n : Nat, acc : Chain) -> Chain =>
            match n
            | 0 => acc
            | m + 1 => build(m, Chain/link(m, acc))
            end;
        def entry() -> /std/Io({}) =>
            let taint = List/length(Proc/args()!);
            /std/print(Nat/to_str(total(build(taint + 3, Chain/stop()), 0) + total(build(taint + 4, Chain/stop()), 1)));
        entry()
        "#;

    let wat = wat(source);

    // No tuple type is a subtype of anything: the printer renders a final, supertype-less struct without a `sub` wrapper, so any `sub` on one of these lines is a prefix chain.
    for line in wat.lines().filter(|line| line.contains("(type $tuple/")) {
        assert!(
            !line.contains("sub"),
            "tuple types must be final and unrelated: {line}"
        );
    }

    // `Chain` is one final `$row/N$/Chain` at the family's width, so the walk needs no cascade at all: the object's type is a fact of the family, and the read is one exact cast followed by the field.
    let functions = functions(&wat);
    let hot = function_with(&functions, "999983");
    assert!(
        hot.body.contains("ref.cast (ref $row/") && hot.body.contains("struct.get $row/"),
        "the walk reads the family at its own exact type: {}",
        hot.body
    );
    // A number's fast path tests for an i31, `ref.test (ref i31)`; a cascade is a test against a concrete type.
    assert!(
        !hot.body.contains("ref.test (ref $"),
        "and needs no roster cascade to find it: {}",
        hot.body
    );

    // The family types are final and unrelated too — the same property, for the rows on this path.
    for line in wat.lines().filter(|line| line.contains("(type $row/")) {
        assert!(
            !line.contains("sub"),
            "family types must be final and unrelated: {line}"
        );
    }
}

/// A rope reference enters its base through its final shapes, never through a cast to the base.
///
/// `$rope/bytes` and `$rope/list` are the supertypes of their carrier's `leaf`, `node` and `view`, and of a list's `version`, and hold no object of their own, so they cannot be final, and wasmtime's `ref.cast` and `ref.test` short-circuit only on an exact match: a cast to a base is the `is_subtype` libcall for every object it ever meets, and a walk over a rope met it at every element. A reference therefore enters the base by testing its carrier's final shapes (`Table::enter`), each one inline comparison, and the read splits test the leaf by its own type. The reason is [`a_tuple_is_read_at_its_own_final_type`]'s, for the one family of types whose base has to stay non-final; the fixture reads a text walked character by character, a list read past a concatenation, a length and an equality, all over ropes.
#[test]
fn a_rope_is_entered_through_its_final_shapes() {
    let source = r#"
        use /std/{Str, Char, Nat, List, Bytes, Proc}

        def entry() -> /std/Io({}) =>
            let n = List/length(Proc/args()!);
            let text = Str/concat(Nat/to_str(n + 7), Str/repeat("é→𝄞", 4));
            let walked = Str/fold(text, 0, (c, a) => (a * 31 + Char/to_nat(c)) % 1000003);
            let items = [..List/range(0, n + 5), ..List/range(n, n + 3)];
            let picked = match List/try_get(items, 6) | some(v) => v | none() => 0 end;
            let again = Str/concat(Nat/to_str(n + 7), Str/repeat("é→𝄞", 4));
            let same = match Str/to_bytes(text) == Str/to_bytes(again) | true => 1 | false => 0 end;
            /std/print(Nat/to_str(walked + picked + Bytes/length(Str/to_bytes(text)) + same));
        entry()
        "#;

    let wat = wat(source);

    for base in ["$rope/bytes", "$rope/list"] {
        assert!(
            wat.lines()
                .any(|line| line.contains(&format!("(type {base} (sub "))),
            "{base} is declared non-final, which is what makes a cast to it a host call"
        );
        let cast = wat.lines().map(str::trim).find(|line| {
            ["ref.cast ", "ref.test ", "br_on_cast"]
                .iter()
                .any(|instruction| line.starts_with(instruction))
                && (line.contains(&format!("(ref {base})"))
                    || line.contains(&format!("(ref null {base})")))
        });
        assert_eq!(cast, None, "no instruction casts to or tests for {base}");
    }

    assert_eq!(run(source), b"231084");
}

/// A byte read in a loop keeps the run it last resolved: the walk `Str/fold` lowers to compares the rope it reads with the one it kept before it splits on the rope's shape, asks the shared `resolve` helper where another rope's run lies flat, a flattened node's cache or a view's base at its offset, bounds the read by the run's length rather than the payload's, which may hold room, and reaches the shared `read` helper at one site a byte of a character, its lead and the three that may continue it, for a node never flattened.
#[test]
fn a_read_in_a_loop_keeps_the_run_it_last_resolved() {
    let wat = wat(r#"
        use /std/{Str, Char, Nat, List, Proc}

        def entry() -> /std/Io({}) =>
            let n = List/length(Proc/args()!);
            let text = Str/concat(Nat/to_str(n + 7), Str/repeat("é→𝄞", 4));
            /std/print(Nat/to_str(Str/fold(text, 0, (c, a) => (a * 31 + Char/to_nat(c)) % 1000003)));
        entry()
        "#);
    let functions = functions(&wat);
    let walks = functions
        .iter()
        .filter(|function| {
            function.body.contains("call $bytes/read") && function.body.contains("loop $")
        })
        .collect::<Vec<_>>();
    assert_eq!(
        walks.len(),
        1,
        "the fold's walk is the one loop reading bytes"
    );
    let walk = walks[0].body;

    for needle in [
        "read_kept_rope",
        "ref.eq",
        "call $bytes/resolve",
        "read_met_node",
        "call $bytes/force",
    ] {
        assert!(
            walk.contains(needle),
            "the walk's read names `{needle}`:\n{walk}"
        );
    }
    assert_eq!(walk.matches("call $bytes/read").count(), 4, "{walk}");
    assert!(!walk.contains("array.len"), "{walk}");

    let resolve = functions
        .iter()
        .find(|function| function.name == "$bytes/resolve")
        .expect("the resolver is emitted beside the walk that calls it")
        .body;
    for needle in [
        "struct.get $rope/bytes/node $cache",
        "struct.get $rope/bytes/view $offset",
        "struct.get $rope/bytes $len",
    ] {
        assert!(
            resolve.contains(needle),
            "the resolver names `{needle}`:\n{resolve}"
        );
    }
    assert!(!resolve.contains("array.len"), "{resolve}");
}

/// A `List/fold` walks its list through a window, as a `Bytes/fold` does: erased as the peel loop that library fold is written as, its loop is handed the window's end and length where a suffix stood, the base every round hands on unchanged being the list its caller binds, and reads each element where it stands rather than building a suffix a turn.
#[test]
fn a_list_fold_walks_its_list_through_a_window() {
    let source = r#"
        use /std/{Nat, List, Proc}

        def entry() -> /std/Io({}) =>
            let n = List/length(Proc/args()!);
            let xs = List/map(List/range(0, 64), (i) => i * 7 + n);
            /std/print(Nat/to_str(List/fold(xs, 7, (x, acc) => (acc * 31 + x) % 65521)));
        entry()
        "#;

    let module = cps_optm_module(source);
    let loops = module
        .live_continuations()
        .filter(|(_, continuation)| {
            continuation
                .debug_name
                .as_deref()
                .is_some_and(|name| name.starts_with("/sys/List/fold"))
        })
        .map(|(_, continuation)| {
            continuation
                .params
                .iter()
                .filter_map(|&param| module.value(param)?.debug_name.clone())
                .collect::<Vec<_>>()
        })
        .collect::<Vec<_>>();
    assert!(!loops.is_empty(), "the fold is a loop:\n{module}");
    for params in &loops {
        for field in ["/end", "/length"] {
            assert!(
                params
                    .iter()
                    .any(|name| name.starts_with("window/") && name.ends_with(field)),
                "the fold's loop is handed the window's {field}: {params:?}"
            );
        }
    }

    assert_eq!(run(source), b"7289");
}

/// A window walk holds its end and its length in words read unsigned. A window counts down to its end, so each field is a length or what a monus of one leaves, which the representation's bounds put below `2³²`: both ride `Repr::Length` round the loop, where an offset grown by a sum each step was bounded by nothing the analysis could see and stayed a reference.
#[test]
fn a_window_walk_holds_its_end_and_length_in_words_read_unsigned() {
    let source = r#"
        use /std/{Str, Bytes, Byte, Nat, List, Proc}

        def entry() -> /std/Io({}) =>
            let n = List/length(Proc/args()!);
            let text = Str/to_bytes(Str/concat(Nat/to_str(n), "abcdefgh"));
            /std/print(Nat/to_str(Bytes/fold(text, 7, (b, acc) => (acc * 31 + Byte/to_nat(b)) % 65521)));
        entry()
        "#;

    let module = cps_optm_module(source);
    let decided = curios_cps::representation(&module).values;
    let fields = module
        .value_ids()
        .filter_map(|value| {
            let name = module.value(value)?.debug_name.as_deref()?;
            (name.starts_with("window/") && (name.ends_with("/end") || name.ends_with("/length")))
                .then_some((name, value))
        })
        .collect::<Vec<_>>();
    assert!(
        fields.iter().any(|(name, _)| name.ends_with("/end"))
            && fields.iter().any(|(name, _)| name.ends_with("/length")),
        "the walk is a window: {fields:?}"
    );
    for (name, value) in fields {
        assert_eq!(
            decided[&value],
            curios_cps::Storage::Raw(curios_cps::Repr::Length),
            "`{name}` rides a word read unsigned"
        );
    }

    assert_eq!(run(source), b"33712");
}

/// A family slot is declared at the carrier its recorded shape names, not at `anyref`.
///
/// `Chain` is `stop() | link(Nat, Chain)`, so its slots are the tag, the family's own row, and one uniform reference for the `Nat` — an i31 or a boxed magnitude, which no single heap type names — and the emitted struct says exactly that: `i32`, `(ref null $row/…$/Chain)`, `anyref`. The tag reads back as the word it is, with nothing to unbox.
///
/// The slots are grouped by carrier rather than by field position, which is what keeps this from widening the family: a carrier's range is as wide as the constructor holding the most fields of it, so constructors agreeing on a carrier share slots and only a disagreement costs width.
#[test]
fn a_monomorphic_slot_carries_its_own_type() {
    let source = r#"
        use /std/{Nat, List, Str, Proc}

        induct Chain : Type
        | stop()
        | link(Nat, Chain)
        end

        def total(c : Chain, acc : Nat) -> Nat =>
            match c
            | stop() => acc
            | link(v, rest) => total(rest, (acc + v) % 999983)
            end;
        def build(n : Nat, acc : Chain) -> Chain =>
            match n
            | 0 => acc
            | m + 1 => build(m, Chain/link(m, acc))
            end;
        def entry() -> /std/Io({}) =>
            let taint = List/length(Proc/args()!);
            /std/print(Nat/to_str(total(build(taint + 3, Chain/stop()), 0) + total(build(taint + 4, Chain/stop()), 1)));
        entry()
        "#;

    let wat = wat(source);

    let declaration = row_declaration(&wat, "Chain");
    let row = declaration
        .split_whitespace()
        .nth(1)
        .expect("a declaration names its type");
    assert!(
        declaration.contains("(field $0 i32)")
            && declaration.contains(&format!("(field $1 (ref null {row}))"))
            && declaration.contains("(field $2 (ref null any))"),
        "the tag is a word, the tail is the family's own row and the `Nat` a uniform reference: {declaration}"
    );

    let functions = functions(&wat);
    let hot = function_with(&functions, "999983");
    assert!(
        reads_row(hot, |field| field == "$0"),
        "the tag is read as the word it is, with nothing to unbox: {}",
        hot.body
    );
    // Every read of a slot lands in a local of the slot's own carrier, so none of them is followed by an unbox. The casts that remain in this walk are the function's own `anyref` parameter and a hoisted literal, and neither is a field.
    let lines: Vec<&str> = hot.body.lines().collect();
    for (index, line) in lines.iter().enumerate() {
        if !line.contains("struct.get") || !line.contains("$row/") {
            continue;
        }
        assert!(
            !lines[index + 1].contains("ref.cast"),
            "a slot read is followed by an unbox: {line} then {}",
            lines[index + 1]
        );
    }
}

/// A type a `Bool` decides between `${left}` and `${right}`, read by a function that matches the `Bool` its callers have already matched, and taken through a loop that reads it in one arm alone. Inlined under an arm that decides the `Bool`, the reader keeps its other arm, which reads the value as the type it is not: no run takes it, and each program answers.
fn decided_twice(left: &str, right: &str, made: &str, read: &str) -> String {
    fill!(
        r#"
        use /std/{Bool, List, Nat, Proc}

        struct P: Type { a: Nat, b: Nat, e: Nat }
        struct Q: Type { c: Nat, d: Nat }

        def Held(b: Bool) -> Type => match b | true => ${left} | false => ${right} end;

        def read(b: Bool, x: Held(b)) -> Nat =>
            match b | true => x.a + x.e | false => ${read} end;

        def walk(b: Bool, k: Nat, x: Held(b), total: Nat) -> Nat =>
            match k
            | 0 => total
            | j + 1 => match b | true => walk(b, j, x, total + x.b) | false => walk(b, j, x, total + 1) end
            end;

        def entry() -> /std/Io({}) =>
            let n = List/length(Proc/args()!);
            let total = match n == 0
                | true => read(false, ${made}) + walk(false, n + 3, ${made}, 0)
                | false => read(true, P{ a = n, b = 2, e = 3 }) + walk(true, n + 3, P{ a = n, b = 2, e = 3 }, 0)
                end;
            /std/print(Nat/to_str(total));
        entry()
        "#,
        left,
        right,
        made,
        read
    )
}

#[test]
fn a_reader_matching_again_on_what_its_caller_matched_answers() {
    for (right, made, read) in [
        ("Q", "Q{ c = n, d = 4 }", "x.d"),
        ("{Nat, Nat}", "(n, 4)", "x.1"),
        ("{Nat, Nat, Nat}", "(n, 4, 5)", "x.1"),
        ("Nat", "n + 4", "x"),
    ] {
        assert_eq!(run(&decided_twice("P", right, made, read)), b"7", "{right}");
    }
}

/// [`decided_twice`] through a function's result: what arrives is answered by a recursive function, so the narrow structure is taken apart across its return, and the arm that reads the wide one's third field runs for neither.
#[test]
fn a_narrow_structure_answered_by_a_call_is_read_as_itself_under_a_wider_ones_arm() {
    let source = r#"
        use /std/{Bool, List, Nat, Proc}
        struct P: Type { a: Nat, b: Nat }
        struct Q: Type { c: Nat, d: Nat, e: Nat }
        def T(b: Bool) -> Type => match b | true => P | false => Q end;
        def narrow(k: Nat, n: Nat) -> P =>
            match k | 0 => P{ a = n, b = n + 2 } | m + 1 => let r = narrow(m, n + m); P{ a = r.b, b = r.a + 1 } end;
        def wide(k: Nat, n: Nat) -> Q =>
            match k | 0 => Q{ c = n, d = n + 2, e = n } | m + 1 => let r = wide(m, n + m); Q{ c = r.d, d = r.c + 1, e = r.e + r.c } end;
        def read(b: Bool, x: T(b)) -> Nat =>
            match b | true => x.a + x.b | false => x.c + x.e end;
        def entry() -> /std/Io({}) =>
            let args = Proc/args()!;
            let n = List/length(args);
            let b = n == 0;
            /std/print(Nat/to_str(match b | true => read(b, narrow(n + 3, n)) | false => read(b, wide(n + 3, n)) end));
        entry()
    "#;

    assert_eq!(run(source), b"11");
}

/// A shift's count is known past every width a value is held at: it bounds what the shift answers by nothing, and zero shifted by it is zero.
#[test]
fn a_shift_by_a_count_past_every_width_answers() {
    let source = r#"
        use /std/{List, Nat, Proc}
        def entry() -> /std/Io({}) =>
            let args = Proc/args()!;
            let n = List/length(args);
            /std/print(Nat/to_str(Nat/shl(n, 18446744073709551615) + Nat/shr(n + 5, 18446744073709551616)));
        entry()
    "#;

    assert_eq!(run(source), b"0");
}

/// A type a `Bool` decides between a scalar and something built, read by a function that matches the `Bool` its callers have already matched. Inlined under an arm that decides it, the reader keeps its other arm, where what was built is compared or branched on as the scalar: no run takes it, and each program answers.
#[test]
fn a_reader_of_a_number_or_of_something_built_answers() {
    let scalars = [
        (
            "Flt",
            "match x < 2.5 | true => 4 | false => 9 end",
            "Flt/of_nat(n)",
        ),
        ("Bool", "match x | true => 4 | false => 9 end", "n < 3"),
        ("Nat", "match x | 0 => 4 | _ => 9 end", "n"),
    ];
    let built = [
        (
            "List(Nat)",
            "List/fold(x, 1, (y, a) => a * 3 + y)",
            "[n, 2]",
        ),
        (
            "Option(Nat)",
            "match x | none() => 1 | some(s) => s + 11 end",
            "Option/some(n)",
        ),
    ];
    for (scalar, reads, scalar_made) in scalars {
        for (made_type, takes, made) in built {
            let source = fill!(
                r#"
                use /std/{Bool, Flt, List, Nat, Option, Proc}

                def Held(b: Bool) -> Type => match b | true => ${scalar} | false => ${made_type} end;

                def read(b: Bool, x: Held(b)) -> Nat => match b | true => ${reads} | false => ${takes} end;

                def go(b: Bool, n: Nat) -> Nat =>
                    match b | true => read(b, ${scalar_made}) | false => read(b, ${made}) end;

                def entry() -> /std/Io({}) =>
                    let n = List/length(Proc/args()!);
                    /std/print(Nat/to_str(go(n == 0, n) * 100 + go(n == 1, n)));
                entry()
                "#,
                scalar,
                made_type,
                reads,
                takes,
                scalar_made,
                made
            );
            assert_eq!(run(&source), b"411", "{scalar} or {made_type}");
        }
    }
}

/// A type a `Bool` decides, read by a function that stores what it is given in a field one type fits: called where the `Bool` is known, it keeps the row its other arm builds, over a constant of the wrong kind, and a row of constants is built at the start on every run. Each program answers, as its control does, whose row is computed.
#[test]
fn a_constant_row_an_arm_no_run_takes_would_build_is_not_built() {
    for made in ["4", "n + 4"] {
        let source = fill!(
            r#"
            use /std/{Bool, Flt, List, Nat, Proc}

            struct Sample: Type { weight: Flt, count: Nat }

            def Held(b: Bool) -> Type => match b | true => Flt | false => Nat end;

            def read(b: Bool, x: Held(b)) -> List(Sample) =>
                match b
                | true => [Sample{ weight = x, count = 3 }]
                | false => [Sample{ weight = 0.5, count = x }]
                end;

            def go(b: Bool, n: Nat) -> List(Sample) =>
                match b | true => read(b, Flt/of_nat(n)) | false => read(b, ${made}) end;

            def total(s: List(Sample)) -> Nat =>
                List/fold(s, 0, (y, a) => a + y.count * 10 + (match y.weight < 1.0 | true => 1 | false => 2 end));

            def entry() -> /std/Io({}) =>
                let n = List/length(Proc/args()!);
                /std/print(Nat/to_str(total(go(n == 0, n)) * 100 + total(go(n == 1, n))));
            entry()
            "#,
            made
        );
        let [raw, optimized] = compiled_both(&source);
        assert_eq!(run_with(&optimized, &[]), b"3141", "{made}");
        let given: &[u8] = if made == "4" { b"4132" } else { b"5132" };
        assert_eq!(run_with(&raw, &["prog"]), given, "{made}");
    }

    for made in ["1", "n"] {
        let source = fill!(
            r#"
            use /std/{Bool, List, Nat, Proc}

            struct P: Type { a: Nat, b: Nat, e: Nat }
            struct Q: Type { c: Nat, d: Nat }
            struct Wrap: Type { inner: P, count: Nat }

            def Held(b: Bool) -> Type => match b | true => P | false => Q end;

            def read(b: Bool, x: Held(b)) -> List(Wrap) =>
                match b
                | true => [Wrap{ inner = x, count = 3 }]
                | false => [Wrap{ inner = P{ a = 0, b = 0, e = 0 }, count = x.d }]
                end;

            def go(b: Bool, n: Nat) -> List(Wrap) =>
                match b | true => read(b, P{ a = n, b = 2, e = 3 }) | false => read(b, Q{ c = ${made}, d = 4 }) end;

            def total(s: List(Wrap)) -> Nat =>
                List/fold(s, 0, (y, a) => a + y.count * 10 + y.inner.a + y.inner.e);

            def entry() -> /std/Io({}) =>
                let n = List/length(Proc/args()!);
                /std/print(Nat/to_str(total(go(n == 0, n)) * 100 + total(go(n == 1, n))));
            entry()
            "#,
            made
        );
        let [raw, optimized] = compiled_both(&source);
        assert_eq!(run_with(&optimized, &[]), b"3340", "{made}");
        assert_eq!(run_with(&raw, &["prog"]), b"4034", "{made}");
    }
}

/// A type a `Bool` decides between a `Bool` and a list, handed on by an arm no run takes to a loop whose parameter states a word, which no list is held in: the program is compiled and answers, as its control does, a number for the list.
#[test]
fn a_list_an_arm_no_run_takes_hands_to_a_flag_is_compiled() {
    for (made_type, reads, made, given) in [
        ("List(Nat)", "weigh(x)", "[n, 2]", b"1432074"),
        ("Nat", "x + 9", "n + 2", b"1232074"),
    ] {
        let source = fill!(
            r#"
            use /std/{Bool, List, Nat, Proc}

            def Held(b: Bool) -> Type => match b | true => Bool | false => ${made_type} end;

            def spin(k: Nat, x: Bool, acc: Nat) -> Nat =>
                match k
                | 0 => acc
                | j + 1 => spin(j, acc < 5, match x | true => acc + j + 1 | false => acc * 2 end)
                end;

            def weigh(x: List(Nat)) -> Nat => List/fold(x, 1, (y, a) => a * 3 + y);

            def read(b: Bool, n: Nat, x: Held(b)) -> Nat =>
                match b | true => spin(n + 3, x, 1) | false => ${reads} end;

            def go(b: Bool, n: Nat) -> Nat =>
                match b | true => read(b, n, n < 3) | false => read(b, n, ${made}) end;

            def entry() -> /std/Io({}) =>
                let n = List/length(Proc/args()!);
                let both = go(n == 0, n) * 100 + go(n == 1, n);
                /std/print(Nat/to_str(both * 1000 + spin(n + 2, n < 1, 2) * 10 + weigh([n])));
            entry()
            "#,
            made_type,
            reads,
            made
        );
        let [raw, optimized] = compiled_both(&source);
        assert_eq!(run_with(&optimized, &[]), b"711053", "{made_type}");
        assert_eq!(run_with(&raw, &["prog"]), given, "{made_type}");
    }
}

/// A number matched as a `Bool` in an arm no run takes, where the arm's own type keeps it a `Nat`: a switch on a number none of its edges answers, one of which hands a list to a flag. The program is compiled whether or not an edge answers the number.
#[test]
fn a_number_matched_as_a_flag_in_an_arm_no_run_takes_is_compiled() {
    for (tag, given) in [("7", b"54"), ("1", b"36")] {
        let source = fill!(
            r#"
            use /std/{Bool, List, Nat, Proc}

            def Held(b: Bool) -> Type => match b | true => Bool | false => Nat end;
            def Kept(b: Bool) -> Type => match b | true => Bool | false => List(Nat) end;

            def spin(k: Nat, x: Bool, acc: Nat) -> Nat =>
                match k
                | 0 => acc
                | j + 1 => spin(j, acc < 5, match x | true => acc + j + 1 | false => acc * 2 end)
                end;

            def weigh(x: List(Nat)) -> Nat => List/fold(x, 1, (y, a) => a * 3 + y);

            def read(b: Bool, k: Nat, x: Held(b), y: Kept(b), acc: Nat) -> Nat =>
                match k
                | 0 => acc
                | j + 1 =>
                    match b
                    | true => read(b, j, x, y, acc + spin(j, y, match x | true => 1 | false => 2 end))
                    | false => read(b, j, x, y, acc + x + weigh(y))
                    end
                end;

            def go(b: Bool, n: Nat) -> Nat =>
                match b | true => n | false => read(b, n + 3, ${tag}, [n, 2], 0) end;

            def entry() -> /std/Io({}) =>
                let n = List/length(Proc/args()!);
                /std/print(Nat/to_str(go(n == 1, n)));
            entry()
            "#,
            tag
        );
        let [raw, optimized] = compiled_both(&source);
        assert_eq!(run_with(&optimized, &[]), given, "{tag}");
        assert_eq!(run_with(&raw, &["prog"]), b"1", "{tag}");
    }
}
