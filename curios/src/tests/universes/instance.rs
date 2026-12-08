//! Two instances of one name: the levels an occurrence carries, and what two of them compare as.

use {
    super::test_support::*, crate::test_support::*, curios_common::fill,
    curios_elab::DEFAULT_BUDGET, curios_module::RootSource, curios_pipeline::Judging,
    curios_pipeline::test_support::*, curios_surface::Entrypoint,
};

/// A signature that instantiates `/std/List/zip` twice: the declared result type spells the global at the levels of `A` and `B`, while `zip_len`'s instantiated result — captured into `Eq/trans`'s solved middle term — carries an inlined copy of the same group at the levels of `a`'s and `b`'s `List` types, related to the former only by cumulativity. `same` is an identity whose universe instance is what pulls the two spellings apart.
const TWO_INSTANCES_OF_ZIP: &str = r#"
    use /std/{Nat, List, Eq, Io, prove}
    use /std/Bool/{False, Holds}
    let same(@T: Type, l: List(T)) -> List(T) => l;
    pub let zip_len(@A: Type, @B: Type, a: List(A), b: List(B), @agree: Holds(List/length(a) == List/length(b)))
        -> Eq()(List/length(List/zip(a, b)), List/length(a)) =>
        match a
        | [] => match b | [] => Eq/refl() | [_, .._] => match prove(@False) end end
        | [x, ..xs] =>
            match b
            | [] => match prove(@False) end
            | [_, ..ys] => Eq/cong((y: Nat) => y + 1, zip_len(xs, ys))
            end
        end;
    pub let use_call(@A: Type, @B: Type, n: Nat, a: List(A), b: List(B),
                     ca: Eq()(List/length(same(a)), n), @agree: Holds(List/length(same(a)) == List/length(b)))
        -> Eq()(List/length(List/zip(same(a), b)), n) =>
        Eq/trans(zip_len(same(a), b), ca);
    Io/pure(())
    "#;

// A `match` arm is checked at the goal read at the constructor value the scrutinee is refined to, and that value is what a metavariable in the arm's expected type gets solved to — here `Eq/refl()`'s `@z`, against `Eq()(len(xs), len(xs))` with `xs := L/cons(x, rest)`. The family is universe-polymorphic through its `A: Type`, so the occurrence needs its level instance; built without one, it would zonk into the definition, where the elaborator's own arity check would refuse a program that is plainly well-typed. Both arms are `Eq/refl()` on purpose: no `rec`, no `Eq/cong`, nothing but the refinement itself. Over a *prelude* family the detector differs — the elaborator's arity check knows only the module's own inductives, so a level-less prelude constructor would pass it and the certifier would refuse the definition instead — and `/std` has no `Type`-valued universe-polymorphic indexed family to state a fixture over, so that rung is held by the build: `/std/Eq`'s own `sym`, `trans`, `cong` and `subst` each match on that universe-polymorphic family and answer with `Eq/refl()` in the arm, and `cargo xtask compiler lint` certifies every `/std` module with the certifier on each build.
#[test]
fn a_refined_scrutinee_carries_the_family_universe_levels() {
    let source = r#"
        use /std/{Nat, Eq}
        induct L(A: Type): pub Type
        | nil()
        | cons(A, L(A))
        end
        let len(xs: L(Nat)) -> Nat =>
            match xs
            | nil() => 0
            | cons(_, rest) => len(rest) + 1
            end;
        let len_self(xs: L(Nat)) -> Eq()(len(xs), len(xs)) =>
            match xs
            | nil() => Eq/refl()
            | cons(x, rest) => Eq/refl()
            end;
        /std/print(Nat/to_str(len(L/cons(1, L/cons(2, L/nil())))))
        "#;

    assert_eq!(run(source), b"2");
}

// A solution committed while a recursive group elaborates is stamped with the group's instance when the group generalizes, as its signatures and registry entries are. `Eq()(a, a)` and `same2()(a, a)` in a constructor's payload solve the hidden `@A` to the family being declared, spelled from before it had an instance; unstamped, the recorded type of the call filling the hidden list would keep that spelling past generalization, where the proof-totality check refuses an instance with no levels. The written `@Wit` is the control, stamped with the payload it sits in.
#[test]
fn a_solution_naming_its_own_group_is_stamped_with_the_groups_instance() {
    for payload in ["Eq()(a, a)", "same2()(a, a)", "Eq(@Wit)(a, a)"] {
        let source = fill!(
            r#"
            use /std/{Eq}
            pub let same2(@A : Type) -> (x : A, y : A) -> Prop => (x, y) => Eq(@A)(x, y);
            induct Wit : pub Type
            | base()
            | tied(a : Wit, p : ${payload})
            end
            /std/print("declared")
            "#,
            payload
        );
        assert_eq!(run(&source), b"declared", "{payload}");
    }
}

// `use_call`'s two spellings of `zip` are two instances of one recursive group, and both checkers accept the program. A member of a group known to terminate is compared, as its group's projection is, at the levels its unfolding holds, and `zip`'s holds none of its own: what it answers is pairs of what it is handed. So the instance of `zip` the result names leaves its callers no level to choose, and the signature keeps the two levels its writer chose, `A`'s and `B`'s, which is what the count pins. Every other level is an occurrence's at a position its family or member is irrelevant in, and finalization settles each at the level its argument or its floor gives it (`UniverseSolver::finalize`): `List(A)` at `A`'s, `Eq()(List/length(same(a)), n)` at zero, and `zip`'s at its floors.
#[test]
fn a_signature_instantiating_one_recursive_definition_twice_keeps_only_its_writers_levels() {
    typecheck_within(DEFAULT_BUDGET, TWO_INSTANCES_OF_ZIP)
        .expect("both checkers accept the program");

    let parameters = universe_parameters(TWO_INSTANCES_OF_ZIP);
    assert_eq!(
        parameters.get("/use_call"),
        Some(&2),
        "the signature kept a level of a member that holds none, or lost one its writer chose: {parameters:?}",
    );
}

/// `U: Type = Type`, a definition whose value holds its level, so each written `U` is an instance of its own, and `V`, another; the statements over calls at `U` each close by `Eq/refl()`: commuted, repeated, cancelled and alone.
const OVER_U: &str = r#"
    use /std/{Nat, Eq}
    let U: Type = Type;
    let V: Type = (Type) -> Type;
    let commuted(g: (Type) -> Nat, h: (Type) -> Nat) -> Eq()(g(U) + h(U), h(U) + g(U)) => Eq/refl();
    let repeated(g: (Type) -> Nat) -> Eq()(g(U) + g(U), g(U) + g(U)) => Eq/refl();
    let cancelled(g: (Type) -> Nat, x: Nat) -> Eq()(g(U) + x - g(U), x) => Eq/refl();
    let alone(g: (Type) -> Nat) -> Eq()(g(U), g(U)) => Eq/refl();
    ${control}
    /std/print("held")
    "#;

/// Two calls of one function at `U` are one only at one level, which a classing joins them at, and nothing else is joined: a commuted statement closes at four parameters, its two domains' and one for each function's calls, where held one without their levels its four `U`s stood at four, so at one instance its type stated `g(Type 0) + h(Type 0) = h(Type 0) + g(Type 1)`. A repeated, a cancelled and a lone statement close at two, a domain's and its calls'. The controls cancel a call at `U` against one at `V` and against another function's, which no join makes one.
#[test]
fn calls_at_a_definition_holding_its_level_close_each_at_its_twins_level() {
    let program = fill!(OVER_U, control = "");
    typecheck_within(DEFAULT_BUDGET, &program).expect("both checkers accept the program");

    let parameters = universe_parameters(&program);
    assert_eq!(
        ["/commuted", "/repeated", "/cancelled", "/alone"].map(|name| parameters.get(name)),
        [Some(&4), Some(&2), Some(&2), Some(&2)],
        "{parameters:?}"
    );

    for control in [
        "let apart_definitions(g: (Type) -> Nat, x: Nat) -> Eq()(g(U) + x - g(V), x) => Eq/refl();",
        "let apart_functions(g: (Type) -> Nat, h: (Type) -> Nat, x: Nat) -> Eq()(g(U) + x - h(U), x) => Eq/refl();",
    ] {
        assert!(
            typecheck_within(DEFAULT_BUDGET, &fill!(OVER_U, control)).is_err(),
            "`{control}` is accepted"
        );
    }
}

/// `k`, a function over a value whose type's sort its caller chooses, stuck on its count so no unfolding makes two calls one, and a statement over its calls closed by `Eq/refl()`.
const AT_TWO_SORTS: &str = r#"
    use /std/{Nat, Eq}
    let k(x: (A: Sort, a: A) -> A, n: Nat) -> Nat => match n | 0 => 0 | m + 1 => k(x, m) end;
    let row(p: (A: Prop, a: A) -> A, n: Nat, y: Nat) -> ${claim} => Eq/refl();
    /std/print("held")
    "#;

/// Two stuck calls whose heads differ in a sort are apart, where their arguments compared alone would be one: `k`, recursive on its count so that a call of it stays stuck, over a lambda at `Type` and over a proof at `Prop` is refused one, alone and in a sum, while the two commuted in a sum and each written twice close. Conversion holds a literal to the former of the other side's type (`own_type`), and at a proposition any two proofs are one, so read at the proof's type the lambda is one with it, and compared apart from their heads, as a reader that left their sorts out compared them, the two calls would be one; compared whole, each is taken at its own sort, where the two are apart. A `k` that discards its recursion unfolds both calls to one value, which conversion rightly holds one. The certifier's twin of this proposition shares the name.
#[test]
fn two_calls_whose_heads_differ_in_a_sort_are_apart_a_lambda_against_a_proof() {
    let (lambda, proof) = ("k((A: Type, a: A) => a, n)", "k(p, n)");
    let program = |claim: String| fill!(AT_TWO_SORTS, claim);

    for claim in [
        fill!(
            "Eq()(${lambda} + ${proof}, ${proof} + ${lambda})",
            lambda,
            proof
        ),
        fill!("Eq()(${lambda} + ${lambda}, ${lambda} + ${lambda})", lambda),
        fill!("Eq()(${proof} + ${proof}, ${proof} + ${proof})", proof),
    ] {
        typecheck_within(DEFAULT_BUDGET, &program(claim.clone()))
            .unwrap_or_else(|error| panic!("`{claim}`: {error}"));
    }
    for claim in [
        fill!("Eq()(${lambda}, ${proof})", lambda, proof),
        fill!("Eq()(${lambda} + y, y + ${proof})", lambda, proof),
    ] {
        assert!(
            typecheck_within(DEFAULT_BUDGET, &program(claim.clone())).is_err(),
            "`{claim}` is accepted"
        );
    }
}

// **A family's payload is read once the witness it resolves through has elaborated, so its vector is its final telescopes'.** `Holder`'s level only types its parameter, and `Sized/Carrier(@Nat)` resolves through a witness written after the family: the family is elaborated after the witness, its payload is solved when its group finalizes, and the level reads irrelevant. A witness whose carrier is built from the family has no such order, and the three are refused together by name, an `induct` and a `struct` alike — where an `induct` once kept the payload unsolved, read every level invariant, and was accepted, and a `struct` in its place was refused for a witness that was written right there.
#[test]
fn a_family_whose_payload_resolves_through_a_later_witness_reads_its_final_telescopes() {
    let program = |family: &str, carrier: &str| {
        fill!(
            r#"
            use /std/{Nat, Str}
            pub concept Sized(T: Type): pub Type { Carrier: Type }
            ${family}
            pub struct Later: pub Type { inner: Holder(Str) }
            satisfy Sized(Nat) { Carrier = ${carrier} }
            /std/print("settled")
            "#,
            family,
            carrier
        )
    };
    let induct = "pub induct Holder(A: Type): pub Type | hold(a: A, held: Sized/Carrier(@Nat)) end";
    let struct_ = "pub struct Holder(A: Type): pub Type { a: A, held: Sized/Carrier(@Nat) }";

    let ordered = family_variances(&program(induct, "Str"));
    assert_eq!(
        ordered.get("/Holder").map(String::as_str),
        Some("*"),
        "a level that only types a parameter stopped reading irrelevant: {ordered:?}",
    );
    // The struct is accepted as the inductive is; only an inductive family's vector is listed.
    family_variances(&program(struct_, "Str"));

    for family in [induct, struct_] {
        let report = error(&program(family, "Later"));
        assert!(
            report.contains("need one another")
                && report.contains("`Holder`")
                && report.contains("`Later`")
                && report.contains("the witness of `Sized(Nat)`"),
            "expected the family, its payload's type and the witness refused as one cycle:\n{report}"
        );
    }
}

// **A bare former passed as a family takes an instance at each payload.** `through(Io, …)` checks both arguments against `Io` at the instance it was passed at, a level above zero since `F` is applied to `Type` as well, and `small(n)` is `Io` at zero. `Io`'s value holds no level, so the two spellings are one term and nothing is required of the pair, which is what the eta-expanded family always was. `/sys/List` and an alias of `Io` read alike.
#[test]
fn a_bare_former_passed_as_a_family_takes_an_instance_at_each_payload() {
    let through = |declarations: &str, family: &str, small: &str, large: &str| {
        fill!(
            r#"
            use /std/{Nat, Io, List}
            ${declarations}
            let through(F: (Type) -> Type, x: F(Nat), y: F(Type)) -> Nat => 0;
            let probe(n: Nat) -> Nat => through(${family}, ${small}, ${large});
            /std/print("held")
            "#,
            declarations,
            family,
            small,
            large
        )
    };
    let io = "let small(n: Nat) -> Io(Nat) => Io/pure(n);";
    let list = "let small(n: Nat) -> List(Nat) => [n];";
    let alias = "let Act(A: Type) -> Type => Io(A);
        let small(n: Nat) -> Act(Nat) => Io/pure(n);
        let large(n: Nat) -> Act(Type) => Io/pure(Nat);";

    for family in [
        through(io, "Io", "small(n)", "Io/pure(Nat)"),
        through(list, "List", "small(n)", "[Nat]"),
        through(alias, "Act", "small(n)", "large(n)"),
        through(io, "(A) => Io(A)", "small(n)", "Io/pure(Nat)"),
        through(list, "(A) => List(A)", "small(n)", "[Nat]"),
    ] {
        assert_eq!(typecheck(&family), Ok(()), "{family}");
    }
}

// **An ordinary function passed bare takes an instance at each argument, as a former does.** `through(const_nat, …)` states `p` over `G(Nat, 0)`, which is `const_nat(Nat, 0)` at the instance `G` was passed at, a level above zero since `G` is applied to `Type` as well. `witness()` proves it over `const_nat` at zero, and the two spellings are apart in a level `const_nat`'s value, a `0`, does not hold: one term, as the eta-expanded function's two redexes always were.
#[test]
fn an_ordinary_function_passed_bare_takes_an_instance_at_each_argument() {
    let through = |function: &str| {
        fill!(
            r#"
            use /std/{Nat, Eq}
            let const_nat(A: Type, x: A) -> Nat => 0;
            let witness() -> Eq()(const_nat(Nat, 0), const_nat(Nat, 0)) => Eq/refl();
            let through(G: (A: Type, x: A) -> Nat, p: Eq()(G(Nat, 0), G(Nat, 0)), q: Eq()(G(Type, Nat), G(Type, Nat))) -> Nat => 0;
            let probe() -> Nat => through(${function}, witness(), Eq/refl());
            /std/print("held")
            "#,
            function
        )
    };

    assert_eq!(typecheck(&through("const_nat")), Ok(()));
    assert_eq!(typecheck(&through("(A, x) => const_nat(A, x)")), Ok(()));
}

// **A former passed at its family's level is the node one written at zero is.** `first`'s body is `x.0`, `Io` over `Nat` where `Both` passes `Io` at the level its family stands at, one above the level of the `Type` `Both` applies it to as well, and its declared type is `Io(Nat)`. The former passed is its η-form, and its application is made the node a written `Io(Nat)` is, which holds no level, so the signature holds no instance of `Io`'s name and no level is compared for it, in either checker.
#[test]
fn a_former_passed_at_its_familys_level_is_the_node_one_written_at_zero_is() {
    let source = r#"
        use /std/{Nat, Bool, Io}
        let small(n: Nat) -> Io(Nat) => Io/pure(n);
        let Both(F: (Type) -> Type) -> Type => {F(Nat), F(Type)};
        let first(x: Both(Io)) -> Io(Nat) => x.0;
        pub let pick(b: Bool, n: Nat, x: Both(Io)) -> Io(Nat) =>
            match b | true => small(n) | false => first(x) end;
        /std/print("picked")
        "#;

    let signatures = signatures(source);
    let first = &signatures["/first"];
    assert!(
        first.ends_with("-> Io(Nat)") && !first.contains("Io.{"),
        "a former's name stands in the signature: {first}",
    );
    assert_eq!(run(source), b"picked");
}

// **A definition carries which of its levels its value holds.** Its body is read at its binders, so a parameter's annotation is unread and what is left is what unfolding two instances would compare: `const_nat` reduces to a numeral and `Act` to a former the level is gone from, each irrelevant in its one level, where `Value`'s former builds a node its family is invariant in. `Curried` answers a lambda, and the level its binder is annotated at is held beside the unread one of `A`: two lambdas met at no function type are compared binder by binder.
#[test]
fn a_definition_carries_the_levels_its_value_holds() {
    let source = r#"
        use /std/{Nat, Str, Io, Result}
        pub let const_nat(A: Type, x: A) -> Nat => 0;
        pub let Act(A: Type) -> Type => Io(A);
        pub struct Value: pub Type { A: Type, read: (Str) -> Result(Str, A) }
        pub let Curried(A: Type) -> (Type) -> Type => (B: Type) => A;
        pub let plain(n: Nat) -> Nat => n;
        /std/print("carried")
        "#;

    let vectors = definition_variances(source);

    assert_eq!(vectors["/const_nat"], "*", "{vectors:?}");
    assert_eq!(vectors["/Act"], "*", "{vectors:?}");
    assert_eq!(vectors["/Value"], "=", "{vectors:?}");
    assert_eq!(vectors["/plain"], "", "{vectors:?}");
    let curried = &vectors["/Curried"];
    assert!(
        curried.contains('*') && curried.contains('='),
        "a lambda left in the reduct is read with its binder, and its parameter without: {vectors:?}",
    );
}

// **A definition whose levels the budget cannot read is refused where it is declared.** `D`'s value is read by reducing `Pick(spin(n), A)`, and a reduction the budget cuts short tells nothing of what the value holds, so the declaration is refused for the budget, as a family's group is. Read as holding every level, `D` was accepted, and the reduction that outran it outran `keep`, which compares two instances of it, there.
#[test]
fn a_definition_whose_levels_outrun_the_budget_is_refused_where_it_is_declared() {
    let source = r#"
        use /std/{Nat}
        pub let spin(n: Nat) -> Nat => match n | 0 => 0 | k + 1 => spin(k) end;
        pub let Pick(n: Nat, _A: Type) -> Type => match n | 0 => Nat | _k + 1 => Nat end;
        pub let D(A: Type) -> Type => Pick(spin(50000), A);
        pub let keep(x: D(Nat)) -> D(Nat) => x;
        /std/print("declared")
        "#;

    let report = typecheck_within(400_000, source).expect_err("the budget cuts `D`'s reading");

    assert!(report.contains("pub let D(A: Type)"), "{report}");
    assert!(report.contains("budget spent"), "{report}");
}

// **A case equation read at another instance holds the two to one.** `even_at(U, n)` is stuck on `n`, and each `U` written mints an instance of its own: the scrutinee's closes at zero and the arm's, which holds a `Type`, at one. The arm's proof rests on the equation the scrutinee recorded, so the two are one instance or the arm proves nothing. The elaborator commits them equal where it reads the equation, and the certifier's key, which keeps its levels, answers the term it is handed. With `Nat` for the inhabitant the two close together unasked, which is the control.
#[test]
fn a_case_equation_read_at_another_instance_holds_the_two_to_one() {
    let program = |inhabitant: &str| {
        fill!(
            r#"
            use /std/{Nat, Bool, Eq}
            let U: Type = Type;
            let even_at(A: Type, n: Nat) -> Bool =>
                match n
                | 0 => true
                | m + 1 => Bool/not(even_at(A, m))
                end;
            let needs(T: Type, inhabitant: T, n: Nat, proof: Eq()(even_at(T, n), true)) -> Nat => n;
            pub let apart(n: Nat) -> Nat =>
                match even_at(U, n)
                | true => needs(U, ${inhabitant}, n, Eq/refl())
                | false => 0
                end;
            /std/print(Nat/to_str(apart(4)))
            "#,
            inhabitant
        )
    };

    for inhabitant in ["Nat", "Type"] {
        assert_eq!(run(&program(inhabitant)), b"4", "{inhabitant}");
    }
}

// **A case equation read at another instance holds its sorts to one as well.** `picked` writes `ins(key, n, k, @Eq/refl())` and has closed, so the sort its proof's `Eq` takes is decided, and `held`'s arm records the same call written again, its sort still open while `held` is checked. The two are apart in that sort and in open levels alone, and the elaborator holds both to one where it reads the equation, so `picked` reduces under the arm as the certifier's key answers it. With the proof a parameter the two calls hold one proof, which is the control.
#[test]
fn a_case_equation_read_at_another_instance_holds_its_sorts_to_one() {
    let program = |binder: &str, proof: &str, passed: &str| {
        fill!(
            r#"
            use /std/{Nat, Bool, Eq}
            use /std/Bool/{True, Holds}
            induct Out: Type
            | added()
            | other()
            end
            let ins(@K: Type, key: K, t: Nat, k: Nat, @same: Eq()(k + 0, k)) -> Out =>
                match t | 0 => Out/added() | p + 1 => ins(key, p, k, @same) end;
            let picked(@K: Type, key: K, n: Nat, k: Nat${binder}) -> Nat =>
                match ins(key, n, k, ${proof}) | added() => 1 | other() => 2 end;
            pub let held(@K: Type, key: K, n: Nat, k: Nat${binder}) -> Holds(
                Nat/max(picked(key, n, k${passed}), 1) == picked(key, n, k${passed})) =>
                match ins(key, n, k, ${proof}) | added() => True/qed() | other() => True/qed() end;
            /std/print("held")
            "#,
            binder,
            proof,
            passed
        )
    };

    assert_eq!(run(&program("", "@Eq/refl()", "")), b"held");
    assert_eq!(
        run(&program(", same: Eq()(k + 0, k)", "@same", ", same")),
        b"held"
    );
}

/// A recursive definition over a family whose level only sizes its parameter: nothing ties the level a written call takes to another call's.
const EVEN: &str = r#"
    use /std/{Bool, Io}
    use /std/Bool/{Holds}
    induct Tree(K: Type): Type | tip(K) | join(Tree(K), Tree(K)) end
    let even(@K: Type, t: Tree(K)) -> Bool =>
        match t | tip(_) => true | join(l, r) => even(l) && even(r) end;
    "#;

// **A statement is one with itself written again under an operator.** The type `held` is declared at spells its implicit arguments and its operator's witness as the metavariables elaboration solved, and the result type spells them substituted. Read as solved, the two are apart in levels alone, which the shortcut holds one; read as they stand, they reduce to an operation whose operands nothing pairs.
#[test]
fn a_statement_is_one_with_itself_written_again_under_an_operator() {
    for statement in [
        "Holds(even(l) && even(r))",
        "Holds(even(l) || even(r))",
        "Holds(even(l) != even(r))",
        "Holds(even(l) == even(r))",
    ] {
        let source = format!(
            "{EVEN}\n let p(@K: Type, l: Tree(K), r: Tree(K), held: {statement}) -> {statement} => held;\n Io/pure(())"
        );
        typecheck(&source).unwrap_or_else(|error| panic!("`{statement}`: {error}"));
    }

    // An alias of the statement, and a function that hands its proof back.
    let aliased = format!(
        "{EVEN}\n let Both(@K: Type, l: Tree(K), r: Tree(K)) -> Prop => Holds(even(l) && even(r));\n let p(@K: Type, l: Tree(K), r: Tree(K), held: Both(l, r)) -> Both(l, r) => held;\n Io/pure(())"
    );
    typecheck(&aliased).expect("an alias of the statement");
    let handed = format!(
        "{EVEN}\n let same(@P: Prop, proof: P) -> P => proof;\n let p(@K: Type, l: Tree(K), r: Tree(K), held: Holds(even(l) && even(r))) -> Holds(even(l) && even(r)) => same(held);\n Io/pure(())"
    );
    typecheck(&handed).expect("the proof handed back by a function");
}

/// **Two instances of a recursive witness's method are one by the levels its unfolding holds, and the groups that reading meets are read once each.** `shown` spells a tree as `Spell/spell` does, so `same` compares the derived witness's method at two instances apart in a level its unfolding does not hold. Reading what the unfolding holds meets `/std/Fmt`'s local loop and a group a reduction mints anew between the loop and itself, each reaching the other through reduction alone: a group met while it is read further out reads the estimate it has there, where reading it anew would climb the two in turn without end, so the elaborator answers within a small budget.
#[test]
fn a_derived_witness_compared_through_a_definition_elaborates_within_a_small_budget() {
    let source = r#"
        use /std/{Eq, Spell, Str}
        induct Tree(A: Type): pub Type | leaf(A) | node(Tree(A), Tree(A)) end
        satisfy (@A: Type, use Spell(A)) -> Spell(Tree(A)) { .. }
        let shown(@A: Type, use Spell(A), t: Tree(A)) -> Str => Spell/spell(t);
        let same(@A: Type, use Spell(A), t: Tree(A)) -> Eq()(shown(t), Spell/spell(t)) =>
            Eq/refl();
        /std/print("ok")
        "#;
    let entrypoint = source.parse::<Entrypoint>().expect("the fixture parses");

    typecheck_with_prelude(
        &Judging {
            budget: 200_000,
            ..Judging::default()
        },
        &entrypoint,
        &RootSource::none(),
    )
    .expect("the two instances are one within the budget");
}

/// **The certifier holds a recursive witness's method compared through a definition one where the elaborator does.** The method is read off a call of the witness and applied, so its call is compared through the field, which keeps the call folded where unfolding it posed the same pair again at every level of the tree; a witness concatenating its subtrees' spellings and one summing their sizes both check within a small budget. Mutation-checked: with the field compared at nothing, the concatenating witness exhausts the budget.
#[test]
fn a_recursive_witness_compared_through_a_definition_is_certified_within_a_small_budget() {
    let witnesses = [
        r#"
        use /std/{Eq, Spell, Str}
        induct Tree(A: Type): pub Type | leaf(A) | node(Tree(A), Tree(A)) end
        satisfy (@A: Type, use Spell(A)) -> Spell(Tree(A)) {
            spell(t) =>
                match t
                | leaf(a) => Spell/spell(a)
                | node(l, r) => Str/concat(Spell/spell(l), Spell/spell(r))
                end,
        }
        pub let shown(@A: Type, use Spell(A), t: Tree(A)) -> Str => Spell/spell(t);
        pub let same(@A: Type, use Spell(A), t: Tree(A)) -> Eq()(shown(t), Spell/spell(t)) =>
            Eq/refl();
        /std/print("ok")
        "#,
        r#"
        use /std/{Eq, Nat}
        pub concept Sized(A: Type): pub Type {
            size(A) -> Nat,
        }
        induct Tree(A: Type): pub Type | leaf(A) | node(Tree(A), Tree(A)) end
        satisfy (@A: Type, use Sized(A)) -> Sized(Tree(A)) {
            size(t) =>
                match t
                | leaf(a) => Sized/size(a)
                | node(l, r) => Sized/size(l) + Sized/size(r)
                end,
        }
        pub let measured(@A: Type, use Sized(A), t: Tree(A)) -> Nat => Sized/size(t);
        pub let same(@A: Type, use Sized(A), t: Tree(A)) -> Eq()(measured(t), Sized/size(t)) =>
            Eq/refl();
        /std/print("ok")
        "#,
    ];
    for source in witnesses {
        let entrypoint = source.parse::<Entrypoint>().expect("the fixture parses");
        let checked = typecheck_with_prelude(&Judging::default(), &entrypoint, &RootSource::none())
            .expect("the program elaborates");

        let refusals = recheck_with_prelude(
            &checked.program,
            &Judging {
                budget: 200_000,
                ..Judging::default()
            },
        );

        assert!(refusals.is_empty(), "{refusals:?}");
    }
}
