//! What postpones until a sibling pins it, and what an unannotated binding infers.

use {super::test_support::*, curios_common::fill};

#[test]
fn an_entry_that_describes_nothing_closes_no_program() {
    // What closes a program is executed through `/std/Program`, and no caller states another contract for it: a `Str` describes nothing to perform, so it is refused as what closes the program, by its type.
    let error = compile(r#""zero""#).unwrap_err();

    assert!(
        error.contains("a program closes with an action a `Program` witness runs")
            && error.contains("this one's type is `/std/Str`"),
        "unexpected report: {error}"
    );
}

#[test]
fn two_holes_held_to_one_type_report_the_implicit_a_reader_can_write() {
    // Each `Option/none()` leaves its payload type open, and `same` holds the two to one type: a pair of unsolved metavariables, which the completing term solves one as the other, the one left being the other call's. Nothing pins it, so the report names that implicit, never a rigid mismatch or an elaboration counter, and closes on writing it.
    let source = r#"
        use /std/{Nat, Option, Io}

        def same(@A: Type, a: A, b: A) -> {} => ();

        def stuck: {} = same(Option/none(), Option/none());

        Io/pure(())
    "#;
    let error = compile(source).map(|_| ()).unwrap_err();
    assert!(
        error.contains("the implicit argument `A` of `Option/none` was not inferred")
            && error.contains("supply it explicitly, `Option/none(@...)`"),
        "unexpected report: {error}"
    );
    assert!(
        !error.contains("type mismatch"),
        "unexpected report: {error}"
    );
    assert!(!mentions_metavar_id(&error), "id leaked: {error}");
}

#[test]
fn an_implicit_a_bang_waits_on_is_reported_at_the_call_the_reader_wrote() {
    // `Proc/exit`'s result type is never pinned, and the `bind` the `!` is elaborated as waits on it: the completing term solves one of the two holes as the other, and leaves the one a report can name with a call the reader wrote, so the report closes on writing it there. The `bind` is no call to write into.
    let source = r#"
        use /std/{print, Proc}

        let _ = Proc/exit(3)!;
        print("x")
    "#;
    let error = compile(source).map(|_| ()).unwrap_err();
    assert!(
        error.contains("the implicit argument `A` of `Proc/exit` was not inferred")
            && error.contains("supply it explicitly, `Proc/exit(@...)`"),
        "unexpected report: {error}"
    );
    assert!(!error.contains("bind"), "unexpected report: {error}");
}

#[test]
fn a_candidate_over_a_lambdas_binder_commits_and_leaves_the_implicit_to_its_own_report() {
    // `f`'s implicit meets `(n: Nat) -> Option(?X)` with `?X` never pinned and minted under the lambda's own binder. The function type binds that binder itself, so the candidate commits with `?X` riding in it, and the honest residue is the implicit nothing inferred, reported at its call.
    let source = r#"
        use /std/{Nat, Option, Io}

        def f(@A: Type, a: A) -> {} => ();

        def stuck: {} = f((n: Nat) => Option/none());

        Io/pure(())
    "#;
    let error = compile(source).map(|_| ()).unwrap_err();
    assert!(
        error.contains("implicit argument `A` of `Option/none` was not inferred"),
        "unexpected report: {error}"
    );
    assert!(
        !error.contains("undecided conversion"),
        "unexpected report: {error}"
    );
}

#[test]
fn a_conversion_parked_under_refinements_notes_the_dependence() {
    // `Below/mk`'s proof checks against `Holds(?c < 0xD800)` — an equation with a side stuck on the unsolved index — and parks under the `code < 0xD800` arm's refinement. Nothing ever pins `?c`, so the survivor's report must say the goal was postponed and note the refinement dependence.
    let source = r#"
        use /std/{Nat, Io}
        use /std/Bool/{True, Holds}

        induct Below: (Nat) -> Prop
        | mk(@code: Nat, proof: Holds(code < 0xD800)): (code)
        end

        def f(code: Nat) -> {} =>
            match code < 0xD800
            | true =>
                let s = Below/mk(True/qed());
                ()
            | false => ()
            end;

        Io/pure(())
    "#;
    let error = compile(source).map(|_| ()).unwrap_err();
    assert!(
        error.contains("undecided conversion"),
        "unexpected report: {error}"
    );
    assert!(
        error.contains("match-arm refinements"),
        "unexpected report: {error}"
    );
}

#[test]
fn a_metavariable_blocked_match_comparison_parks_until_the_index_lands() {
    // The proof argument is checked before anything pins `@b`, against `Holds(0 < Bytes/length(?b))` — an equation with a side stuck on the metavariable. The goal must park and discharge once the witness argument solves `?b`, in either argument order.
    let source = r#"
        use /std/Str/{Valid}
        use /std/{Nat, Byte, Bytes, Io}
        use /std/Bool/{True, Holds}

        def proof_first(@b: Bytes, nz: Holds(0 < Bytes/length(b)), w: Valid(b)) -> {} => ();

        def call(h: Byte, t: Bytes, valid: Valid(0x[h, ..t])) -> {} =>
            proof_first(True/qed(), valid);

        Io/pure(())
    "#;
    assert!(compile(source).is_ok());
}

#[test]
fn a_packed_literal_decomposes_against_its_folded_spine() {
    // The packed-literal view's acceptance shape: `raw(0x[])` folds to the literal `0x[1]`, so recovering the injectivity lemma's implicits needs `append(0x[], ?h) ≡ 0x[1]` and the concat suffix against the same literal — the length-directed decomposition, since no shape congruence relates `Bytes` to `BytesAppend`/`BytesConcat`.
    let source = r#"
        use /std/{Byte, Bytes, Eq, Io}
        use /std/Bool/{True, False, Holds}

        def head_of(x: Bytes) -> Byte =>
            match x | 0x[] => 0 | 0x[h, .._] => h end;

        def heads_agree(@s: Bytes, @t: Bytes, p: Eq()(s, t)) -> Eq()(head_of(s), head_of(t)) =>
            match p | refl(@z) => Eq/refl() end;

        def cons_inj_head(
            @h1: Byte,
            @t1: Bytes,
            @h2: Byte,
            @t2: Bytes,
            p: Eq()(0x[h1, ..t1], 0x[h2, ..t2]),
        ) -> Eq()(h1, h2) =>
            heads_agree(p);

        def raw(x: Bytes) -> Bytes =>
            match x
            | 0x[] => 0x[1]
            | 0x[h, ..t] => match h == 1 | true => 0x[0, ..raw(t)] | false => 0x[1, ..t] end
            end;

        def probe(zt: Bytes, p: Eq()(raw(0x[]), raw(0x[1, ..zt]))) -> False =>
            Eq/subst((m: Byte) => Holds(m == 1), cons_inj_head(p), True/qed());

        Io/pure(())
    "#;
    assert!(compile(source).is_ok());
}

#[test]
fn a_dependent_result_action_auto_lifts_through_bang() {
    // `Io/Future/new : (@A: Type) -> Io(Io/Future(A))` names its binder in the result, so the auto-lift oracle can key it only by opening the declared telescope before reading the head. The `!` must insert the `Lift(Io, Io/Try(Io/Error))` embedding without an explicit `lift(...)`.
    let source = r#"
        use /std/{Nat, Option, Io}

        def program() -> Io/Try(Io/Error, Nat) =>
            let f = Io/Future/new()!;
            let () = Io/Future/fill(f, 7)!;
            let n = Option/unwrap_or(Io/Future/poll(f)!, 0);
            Io/Try/pure(n);

        Io/pure(())
    "#;
    assert!(compile(source).is_ok());
}

#[test]
fn a_list_element_lambda_body_solves_against_the_element_metavariable() {
    // The root cause of `a_solved_metavariable_in_a_candidate_does_not_strand_the_wake_cascade`, reached another way: checked as a list element, `map`'s result metavariable reaches the lambda body's conversion still spelling solved metavariables whose spines carry out-of-scope binders, and the unmaterialized scope check refused the ground `Option(A)`.
    let source = r#"
        use /std/{Option, Io}

        def probe(@A: Type, body: Io(A)) -> Io(Option(A)) =>
            Io/select([Io/bind(body, (a) => Io/pure(Option/some(a)))]);

        /std/Io/pure(())
    "#;
    assert!(compile(source).is_ok());
}

#[test]
fn a_solved_metavariable_in_a_candidate_does_not_strand_the_wake_cascade() {
    // `f`'s value type is pinned only by the later `Io/Future/fill`, and the chain back to the `Io/Future/new` type argument runs through solved metavariables whose spines carry the continuation binder. `solve` must materialize committed solutions before its scope analysis, or the ground candidate is refused for a name that only rides a solved spine.
    let source = r#"
        use /std/{Option, Io, Nat}
        def probe() -> Io({}) =>
            let f = Io/Future/new()!;
            let () = Io/Future/fill(f, Option/some(1))!;
            Io/pure(());
        probe()
    "#;
    assert!(compile(source).is_ok());
}

#[test]
fn a_conversion_held_up_by_a_goal_and_an_implicit_still_reports_postponement() {
    // A conversion that written goals *alone* hold up is reported as the goals' own (`goal::a_hole_where_a_congruences_function_belongs_reports_as_a_goal_with_its_obligation`). Here the goal, applied to a product `d`'s implicit is a factor of, meets a product `g`'s implicit is a factor of: neither side is read without the other, so the survivor watches the goal and both implicits, reporting as a postponement naming each by what it is: never by an id, which is elaboration state the reader cannot decode. The sides show every solved metavariable beside the open ones — `?(k * ?)`, not `?(?)` — because display materializes tolerantly.
    let source = r#"
        use /std/{Nat, Eq}
        def g(@n : Nat, h : Eq()(n * 2, 7)) -> {} => ();
        def stuck(k : Nat, d : (@m : Nat) -> Eq()(k * m, 7)) -> {} => g(Eq/cong(?, d()));
        /std/Io/pure(())
    "#;

    let error = compile(source).unwrap_err();

    assert!(
        error.contains("undecided conversion"),
        "unexpected error: {error}"
    );
    assert!(
        error.contains("between: `?(k * ?)`"),
        "unexpected error: {error}"
    );
    // Each call the reader wrote that leaves an implicit open is a place to write it, and the report closes on them.
    assert!(
        error.contains("supply one explicitly, `g(@...)` or `d(@...)`"),
        "unexpected error: {error}"
    );
    // The goal is named in the sentence and shown as the report's second place.
    assert!(
        error.contains("never solved: a written goal `?`,")
            && error.contains("\n├─ this goal `?` was never solved; "),
        "unexpected error: {error}"
    );
    assert!(!mentions_metavar_id(&error), "id leaked: {error}");
}

#[test]
fn lambda_argument_postpones_until_a_sibling_pins_its_domain() {
    // `with((pair) => pair.0, xs)`: the inserted implicit `?A` is the lambda's domain *and* `xs`'s element type, but `xs : List(?A)` is checked after the lambda. Elaboration must postpone the lambda (its domain is an unsolved metavar, and its body projects `pair.0`) until `xs` pins `?A`, then re-check it. Guards the lambda-domain arm of `blocked_on_metavar`; without it this fails "not a tuple". Checked at the type-check level — the inference is the point, not lowering. (`with` is local: the std maps take their collection first, which would pin `?A` before the lambda and vacate the scenario.)
    let source = r#"
        use /std/{List}
        use /std/{Nat}
        def with(@A : Type, @B : Type, f : (A) -> B, xs : List(A)) -> List(B) =>
            List/map(xs, f);
        def first(xs : List({ Nat, Nat })) -> List(Nat) =>
            with((pair) => pair.0, xs);
        /std/Io/pure(())
    "#;

    assert!(typecheck(source).is_ok());
}

#[test]
fn empty_array_postpones_until_a_sibling_pins_its_element_type() {
    // `pick([], cat)`: the inserted implicit `?A` is the empty array's type *and* `combine`'s domain. The empty-array literal `[]` borrows its element type from the expected (check-only intro), so against the bare metavar `?A` it cannot elaborate. Elaboration must postpone it until the sibling `cat` grounds `?A := List(?T)`, then re-check — at which point the `List(Nat)` result pins `?T`. Exercises the array arm of `blocked_on_metavar`; without it this fails "type mismatch" eagerly. `cat` is declared here rather than taken from `/std` because concatenation is literal syntax, which cannot be passed as a value.
    let source = r#"
        use /std/{List}
        use /std/{Nat}
        def cat(@T : Type, a : List(T), b : List(T)) -> List(T) => [..a, ..b];
        def pick(@A : Type, fallback : A, combine : (A, A) -> A) -> A =>
            combine(fallback, fallback);
        def go : List(Nat) =
            pick([], cat);
        /std/Io/pure(())
    "#;

    assert!(typecheck(source).is_ok());

    // With no sibling to ground the element type and no result type to pin it, the postponed `[]` re-checks against a bare metavar and is rejected — graceful degradation, no new acceptance.
    let unpinned = r#"
        use /std/{List}
        def id(@A : Type, x : A) -> A => x;
        let bad = id([]);
        /std/Io/pure(())
    "#;

    let refusal = typecheck(unpinned).unwrap_err();
    assert!(
        refusal.contains("the type of this expression cannot be inferred"),
        "{refusal}"
    );
}

#[test]
fn continuation_postpones_until_the_result_type_pins_its_codomain() {
    // A `!` region whose tail is `Parse/pure((x, x))` — a *bare tuple*, checkable only against a known tuple type. The expected type reaches the tail solely through each bind's result metavar `?B`, which the turnaround solves *after* the continuation is checked. Elaboration must postpone the continuation lambda (its codomain `M(?B)` carries a result metavar) until `expect` grounds `?B` against the concrete `Parse(Bytes, { Byte, Byte })`, then re-check it. Guards the codomain arm of `blocked_on_metavar`; without it the tail fails "unexpected tuple".
    let source = r#"
        use /std/{Bytes, Parse}
        use /std/{Byte}
        def pair() -> Parse(Bytes, { Byte, Byte }) =>
            let x = Parse/bytes/byte()!;
            Parse/pure((x, x));
        /std/Io/pure(())
    "#;

    assert!(typecheck(source).is_ok());

    // With no concrete result type nothing says which monad the region sequences in, and the region is refused for it — graceful degradation, no new acceptance. The unpinned region is an unannotated local lambda's body, whose result is inferred.
    let unpinned = r#"
        use /std/{Parse}
        let bad = () =>
            let x = Parse/bytes/byte()!;
            Parse/pure((x, x));
        /std/Io/pure(())
    "#;

    let refusal = typecheck(unpinned).unwrap_err();
    assert!(
        refusal.contains("the monad of this region was never determined"),
        "{refusal}"
    );
}

#[test]
fn closure_returning_a_bare_projection_compiles() {
    // A closure whose body *is* a tuple projection (`(pair) => pair.0`), handed to a higher-order function over an empty array, never constructs a tuple anywhere in the module. The wasm `Table` declares a tuple type for each arity the module builds, so it holds none this projection could read through, and the read is emitted as the refusal of a path no value reaches: asked for a type of the projection's own arity, the `Table` would panic with "`Table` lacks tuple type for arity `1`".
    let source = r#"
        use /std/{List}
        use /std/{Nat}
        def mapped : List(Nat) = List/map(@{ Nat, Nat }, @Nat, [], (pair) => pair.0);
        /std/print(/std/Nat/to_str(List/length(mapped)))
    "#;

    assert!(compile(source).is_ok());
}

#[test]
fn typeless_let_infers_a_literal_body() {
    // A local `let` with no type annotation infers the body's type (`Nat` here) and compiles end-to-end.
    let source = r#"
        def subject : /std/Nat = let n = 5;
        n;
        /std/Io/pure(())
    "#;

    assert!(compile(source).is_ok());
}

#[test]
fn typeless_let_binds_an_annotated_closure() {
    // The composite feature: a typeless local `let` binds an annotated closure. The closure's type is synthesized from its annotation (Infer-mode `elaborate_func`), the let's type is inferred from it, and `f(5)` checks and compiles all the way to wasm.
    let source = r#"
        use /std/{Nat}
        def subject : /std/Nat = let f = (x : Nat) => x;
        f(5);
        /std/Io/pure(())
    "#;

    assert!(compile(source).is_ok());
}

#[test]
fn closure_annotation_must_match_the_expected_domain() {
    // In checking position the param annotation is verified against the expected function type's domain — a wrong annotation is a type mismatch.
    let source = r#"
        use /std/{Nat, Bool}
        def f : (Nat) -> Nat = (x : Bool) => x;
        def subject : /std/Nat = f(5);
        /std/Io/pure(())
    "#;

    let error = compile(source).unwrap_err();

    assert!(error.contains("mismatch"), "unexpected error: {error}");
}

#[test]
fn bare_typeless_let_closure_cannot_be_inferred() {
    // Neither the body nor a later line says what `x` is, so a typeless `let` binding a bare closure is refused, naming the parameter whose type nothing determines.
    let source = r#"
        let f = (x) => x;
        /std/print("")
    "#;

    let error = compile(source).unwrap_err();

    assert!(
        error.contains("the type of the parameter `x` was never determined"),
        "unexpected error: {error}"
    );
}

/// A function's type written with `=>` is a function, refused as one wherever a type stands, ahead of what its parameters leave out, and told the arrow of a type. One where a value of another type is due is told of no arrow.
#[test]
fn a_function_where_a_type_stands_is_told_the_arrow_of_a_type() {
    let program = |item: &str| {
        fill!(
            r#"
            use /std/{Nat, List, Io}
            ${item}
            Io/pure(())
            "#,
            item
        )
    };
    let arrow = "unexpected function\n│  expected: `Type`\n│  `=>` makes a function, and a type stands here\n│  a function's type is written with `->`, `(A) -> B`";

    for item in [
        "def g(f: (Nat) ${arrow} Nat) -> Nat => f(1);",
        "def f: (n: Nat) ${arrow} Nat = (n) => n;",
        "struct Step: pub Type { run: (Nat) ${arrow} Nat }",
        "def fs: List((Nat) ${arrow} Nat) = [];",
    ] {
        let report = compile(&program(&item.replace("${arrow}", "=>"))).unwrap_err();
        assert!(report.contains(arrow), "{item}: {report}");

        let written = compile(&program(&item.replace("${arrow}", "->")));
        assert!(written.is_ok(), "{item}: {written:?}");
    }

    let value = compile(&program("def n: Nat = (x) => x;")).unwrap_err();
    assert!(
        value.contains("unexpected function") && !value.contains("`->`"),
        "{value}"
    );
}

/// A parameter written `_` has no name to quote, so the report describes it and the advice writes it as the program does.
#[test]
fn a_wildcard_parameter_nothing_types_is_described_rather_than_quoted() {
    let source = r#"
        let f = (_) => true;
        /std/print("")
    "#;

    let error = compile(source).unwrap_err();

    assert!(
        error.contains("the type of a parameter was never determined")
            && error.contains("annotate the parameter, `(_: T) => ...`")
            && !error.contains("`_`"),
        "unexpected error: {error}"
    );
}

#[test]
fn typecheck_accepts_a_well_typed_program() {
    // The fast path stops after `elaborate → zonk`; a well-typed program passes without running erase/cps/optimize/wasm.
    assert!(typecheck("/std/print(/std/Nat/to_str(0))").is_ok());
}

// `?G(n)` against a term over the bound `n` is a pattern, and abstracting `n` is its one solution: the constant family for a type that does not mention it, a nominal one included, which imitation answers with a family over `n` and then holds `n` to its argument.
#[test]
fn a_family_applied_to_its_binder_is_solved_by_abstraction() {
    let source = r#"
        use /std/{Bool, Nat, Option, Io}

        def fam_of(@G: (Nat) -> Type, g: (n: Nat) -> G(n)) -> Nat => 0;
        def fam(b: Bool) -> Type => Nat;
        def app(@F: (Nat) -> Type, f: (F(0)) -> Type, g: (n: Nat) -> F(n)) -> Nat => 0;

        def a: Nat = fam_of((n) => Nat);
        def b: Nat = fam_of((n) => n);
        def c: Nat = fam_of((n) => Option/some(3));
        def d: Nat = app(fam, (n) => true);

        Io/pure(())
    "#;

    assert_eq!(typecheck(source), Ok(()));
}

#[test]
fn a_hole_nothing_solved_is_refused_where_its_term_is_written() {
    // A literal's element type and an omitted implicit are holes minted for a written term, and the report that nothing solved one stands at that term, in a declaration and in a program's tail alike. Placed by the occurrence the report's walk happens to meet, it stood at the declaration's label, a line its reader did not get wrong, and in a tail, which no declaration labels, at no place at all.
    for (source, line, term) in [
        (
            "use /std/{Nat, Io}\ndef count: Nat =\n    let empty = [];\n    1;\nIo/pure(())\n",
            "let empty = [];",
            "[]",
        ),
        (
            "use /std/{Nat, Option, Io}\ndef count: Nat =\n    let nothing = Option/none();\n    1;\nIo/pure(())\n",
            "let nothing = Option/none();",
            "Option/none()",
        ),
        (
            "use /std/{Io}\nlet empty = [];\nIo/pure(())\n",
            "let empty = [];",
            "[]",
        ),
        (
            "use /std/{Option, Io}\nlet nothing = Option/none();\nIo/pure(())\n",
            "let nothing = Option/none();",
            "Option/none()",
        ),
    ] {
        let error = compile(source).map(|_| ()).unwrap_err();
        let lines = error.lines().collect::<Vec<_>>();
        let shown = lines
            .iter()
            .position(|shown| shown.contains(line))
            .unwrap_or_else(|| panic!("the report shows the line `{line}`: {error}"));
        let column = lines[shown].find(term).expect("the line holds the term");
        let carets = lines.get(shown + 1).copied().unwrap_or_default();
        assert_eq!(
            (carets.find('^'), carets.matches('^').count()),
            (Some(column), term.len()),
            "the report stands under `{term}`: {error}"
        );
    }
}
