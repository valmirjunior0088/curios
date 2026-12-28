//! Declaring, constructing and matching an inductive family, indexed or not, and the arms inversion prunes.

use {
    super::test_support::*,
    curios_common::fill,
    curios_core::{Bound, Cases, Enter, Match, Subterm, Term},
    curios_surface::Entrypoint,
};

#[test]
fn a_goal_mentioning_a_type_param_compiles() {
    // `pick` is polymorphic in `A`, and the `match c` has nothing expected of it. Its goal metavariable is solved to `A` — a binder local to `pick`'s telescope. zonk must realign that solution to the enclosing binders when it splices it back in; otherwise `A` dangles as a free var after the module is re-closed and `erase` rejects it with `unbound variable`. Guards zonk's binder realignment.
    let source = r#"
        use /std/{Bool}
        def pick(A : Type, a : A, b : A, c : Bool) -> A =>
            match c
            | false => a
            | true => b
            end;
        def subject : /std/Nat = pick(/std/Nat, 1, 2, true);
        /std/Io/pure(())
    "#;

    assert!(compile(source).is_ok());
}

#[test]
fn projection_through_a_stuck_inductive_payload_compiles() {
    // `Fmt/print`'s return type is `format_type_with(Io({}), parse(s))`, so erasing `print` evaluates `parse(s)` at compile time with a *symbolic* `s`. The `Parse` combinator's result is a `Result` inductive whose discriminant is therefore stuck, and the inlined `success` payload is reached by a projection. `erase` must take that projection through the neutral payload `match` (every variant carries the field at the same index) instead of demanding a literal `TupleType`. Guards the projection's erasure; without it this panics `erase: projected a non-tuple/struct`.
    let source = r#"
        use /std/{Fmt, Bytes}
        Fmt/print("% is %")("a")(1)
    "#;

    assert!(compile(source).is_ok());
}

#[test]
fn checked_constructor_postpones_a_tuple_under_a_holed_type_arg() {
    // `Result/success((a, a))` checked against a known `Result(...)`. The tuple is an introduction form whose parameter type is the inserted implicit `?A`, so it can't be checked until `?A` is known. Elaboration postpones it, unifies the result against the expected `Result` — solving `?A` (the success type, which the tuple's own result witnesses) and the *phantom* `?E` (the failure type, carried only by the expected type) — then re-checks the tuple. Guards the result-directed argument order in `elaborate_apply`; without it this fails "unexpected tuple".
    let source = r#"
        use /std/{Result}
        use /std/{Nat}
        def f(a : Nat) -> Result(Nat, { Nat, Nat }) =>
            Result/success((a, a));
        def r : Result(Nat, { Nat, Nat }) = f(7);
        /std/Io/pure(())
    "#;

    assert!(compile(source).is_ok());

    // In infer position nothing pins the failure type, which no argument of `success` holds, and the constructor is refused for it — graceful degradation, no new acceptance of un-annotated constructors. The infer position is a typeless local `let`: the entrypoint tail is always checked.
    let unpinned = r#"
        use /std/{Result}
        let bad = Result/success((1, 1));
        /std/Io/pure(())
    "#;

    let refusal = compile(unpinned).unwrap_err();
    assert!(
        refusal.contains("the implicit argument `E` of `Result/success` was not inferred"),
        "{refusal}"
    );
}

#[test]
fn match_arm_arity_is_checked_statically() {
    // Each arm's binder count is checked against the constructor's registry telescope at elaboration time.
    let source = r#"
        use /std/{Result}
        use /std/{Nat, Bytes}
        def f(r : Result(Nat, Bytes)) -> Nat =>
            match r
            | success(value, extra) => value
            | failure(_) => 0
            end;
        f(Result/success(7))
    "#;

    let error = compile(source).unwrap_err();

    assert!(
        error.contains("`success` takes 1 payload\n│  written: 2"),
        "unexpected error: {error}"
    );
}

#[test]
fn non_pub_inductive_constructors_are_usable_in_the_declaring_module() {
    // Constructors are exactly as visible as their inductive: a non-`pub` inductive is module-local but fully usable where it is declared.
    let source = r#"
        use /std/{Nat}
        induct Opt : Type
        | none()
        | some(Nat)
        end
        def subject : /std/Nat = match Opt/some(7)
        | none() => 0
        | some(n) => n
        end;
        /std/Io/pure(())
    "#;

    assert!(compile(source).is_ok());
}

#[test]
fn non_pub_inductive_constructors_stay_private_across_modules() {
    // The same inductive declared inside a submodule is not reachable from the parent: the inductive's own visibility still gates the outside.
    let source = r#"
        pub mod m {
            induct Secret : Type
            | hide(/std/Nat)
            end
        }
        m/Secret/hide(7)
    "#;

    let refusal = compile(source).unwrap_err();
    assert!(refusal.contains("`Secret` is private to `/m`"), "{refusal}");
}

#[test]
fn match_on_a_non_inductive_scrutinee_is_rejected_directly() {
    // Matching inductive constructors on a non-inductive value reports the real problem rather than a downstream projection error.
    let source = r#"
        use /std/{Nat}
        match 7
        | success(value) => value
        end
    "#;

    let error = compile(source).unwrap_err();

    assert!(
        error.contains("constructor arms match a value of an inductive type"),
        "unexpected error: {error}"
    );
}

#[test]
fn new_style_inductive_match_compiles_end_to_end() {
    // The same program with correct arities compiles through to wasm: the `Result` declaration takes the intrinsic-inductive path (`InductType`, `Variant`, `Match`) and erases to its runtime shape.
    let source = r#"
        use /std/{Result}
        use /std/{Nat, Bytes}
        def f(r : Result(Bytes, Nat)) -> Nat =>
            match r
            | success(value) => value
            | failure(_) => 0
            end;
        def subject : /std/Nat = f(Result/success(7));
        /std/Io/pure(())
    "#;

    assert!(compile(source).is_ok());
}

#[test]
fn indexed_inductive_declares_constructs_and_matches() {
    // Indexed inductives, end to end: an indexed `Vec` declares (head index telescope, named/`@` payload binders, per-case targets), constructs with `@T`/`@m` inferred — `Nat/succ(?m)` unifies against the annotation's `2` — and matches at a goal that names no index (Rung 0: arms are typed from the constructor telescopes; indices ride along), compiling through to wasm.
    let source = r#"
        use /std/{Nat}
        induct Vec(T : Type) : (n : Nat) -> Type
        | nil() : (0)
        | cons(@m : Nat, x : T, xs : Vec(T)(m)) : (Nat/succ(m))
        end
        def len(@T : Type, @n : Nat, v : Vec(T)(n)) -> Nat =>
            match v
            | nil() => 0
            | cons(@m, x, xs) => Nat/add(len(xs), 1)
            end;
        def v : Vec(Nat)(2) = Vec/cons(10, Vec/cons(20, Vec/nil()));
        def subject : /std/Nat = len(v);
        /std/Io/pure(())
    "#;

    assert!(compile(source).is_ok());
}

#[test]
fn indexed_inductive_without_params_and_unnamed_index_compiles() {
    // The head's index names are optional (`: (Nat)`), and an inductive can be indexed without being parameterized. Targets are arbitrary index expressions — here distinct literals — and conversion compares them pointwise: `Tag(7)` accepts `Tag/b` and the match dispatches on the tag as ever.
    let source = r#"
        use /std/{Nat, Bytes}
        induct Tag : (Nat) -> Type
        | a() : (0)
        | b() : (7)
        end
        def t : Tag(7) = Tag/b();
        def subject : /std/Bytes = match t
        | a() => /std/Str/to_bytes("a")
        | b() => /std/Str/to_bytes("b")
        end;
        /std/Io/pure(())
    "#;

    assert!(compile(source).is_ok());
}

#[test]
fn indexed_inductive_goal_reads_the_index() {
    // The goal `Vec(T)(Nat/add(n, m))` names the length index; each arm checks against the goal at that case's target index (`0` for nil, `Nat/succ(j)` for cons), and the whole match at the scrutinee's actual index. The cons arm converges via `Nat/add`'s definitional successor peeling.
    let source = r#"
        use /std/{Nat}
        induct Vec(T : Type) : (n : Nat) -> Type
        | nil() : (0)
        | cons(@m : Nat, x : T, xs : Vec(T)(m)) : (Nat/succ(m))
        end
        def append(@T : Type, @n : Nat, @m : Nat, v : Vec(T)(n), w : Vec(T)(m)) -> Vec(T)(Nat/add(n, m)) =>
            match v
            | nil() => w
            | cons(@j, x, xs) => Vec/cons(x, append(xs, w))
            end;
        def a : Vec(Nat)(2) = Vec/cons(1, Vec/cons(2, Vec/nil()));
        def b : Vec(Nat)(1) = Vec/cons(3, Vec/nil());
        def c : Vec(Nat)(3) = append(a, b);
        /std/Io/pure(())
    "#;

    assert!(compile(source).is_ok());
}

#[test]
fn index_refinement_learns_inside_the_arm() {
    // Index refinement: a scrutinee index that is a stable key is refined to the case's target inside the arm. Three faces of it:
    // - `subst` casts `Vec(Bytes)(n)` to `Vec(Bytes)(m)` through an `Eq(Nat)(n, m)` at a goal that names no index — the equality is learned (`n := z`, `m := z`), not eliminated;
    // - `sym` is J-style elimination at its goal alone;
    // - `f`'s nil arm uses a hypothesis demanding `Vec(T)(0)` — legal because the arm refines `n := 0`.
    let source = r#"
        use /std/{Nat, Bytes}
        induct Vec(T : Type) : (n : Nat) -> Type
        | nil() : (0)
        | cons(@m : Nat, x : T, xs : Vec(T)(m)) : (Nat/succ(m))
        end
        induct Eq(A : Type) : (x : A, y : A) -> Type
        | refl(z : A) : (z, z)
        end
        def subst(@n : Nat, @m : Nat, p : Eq(Nat)(n, m), v : Vec(Bytes)(n)) -> Vec(Bytes)(m) =>
            match p
            | refl(z) => v
            end;
        def sym(@A : Type, @x : A, @y : A, p : Eq(A)(x, y)) -> Eq(A)(y, x) =>
            match p
            | refl(z) => Eq/refl(z)
            end;
        def zonly(@T : Type, v : Vec(T)(0)) -> Nat => 9;
        def f(@T : Type, @n : Nat, v : Vec(T)(n), w : Vec(T)(n)) -> Nat =>
            match v
            | nil() => zonly(w)
            | cons(@j, x, xs) => 1
            end;
        def a : Vec(Bytes)(0) = Vec/nil();
        def p : Eq(Nat)(0, 0) = Eq/refl(0);
        def b : Vec(Bytes)(0) = subst(p, a);
        def q : Eq(Nat)(3, 3) = sym(Eq/refl(3));
        def subject : /std/Nat = f(Vec/nil(@Bytes), Vec/nil());
        /std/Io/pure(())
    "#;

    assert!(compile(source).is_ok());
}

#[test]
fn empty_inductive_compiles_and_vacuous_match_eliminates_it() {
    // An inductive may declare zero cases — `False`. Its eliminator is a match with zero arms: every omission is vacuously justified, so the match checks at any goal and compiles through erasure and codegen.
    let source = r#"
        induct False : Type
        end
        def absurd(A : Type, v : False) -> A =>
            match v
            end;
        def subject : /std/Nat = 5;
        /std/Io/pure(())
    "#;

    assert!(compile(source).is_ok());
}

#[test]
fn inversion_prunes_impossible_arms_and_solves_binders() {
    // Inversion: at `Vec(T)(Nat/succ(n))` the nil arm's target `0` clashes definitely with the successor spine, so the arm is omitted — checker-verified, no `impossible` keyword — and erase fills its dispatch slot with an unreachable body. In the cons arm the unifier decomposes `Nat/succ(n) ~ Nat/succ(j)` and pins `j := n`, which is what types `xs : Vec(T)(j)` at the declared `Vec(T)(n)`.
    let source = r#"
        use /std/{Nat, Bytes}
        induct Vec(T : Type) : (n : Nat) -> Type
        | nil() : (0)
        | cons(@m : Nat, x : T, xs : Vec(T)(m)) : (Nat/succ(m))
        end
        def first(@T : Type, @n : Nat, v : Vec(T)(Nat/succ(n))) -> T =>
            match v
            | cons(@j, x, xs) => x
            end;
        def rest(@T : Type, @n : Nat, v : Vec(T)(Nat/succ(n))) -> Vec(T)(n) =>
            match v
            | cons(@j, x, xs) => xs
            end;
        def v : Vec(Bytes)(2) = Vec/cons(/std/Str/to_bytes("a"), Vec/cons(/std/Str/to_bytes("b"), Vec/nil()));
        def w : Vec(Bytes)(1) = rest(v);
        def subject : /std/Bytes = first(w);
        /std/Io/pure(())
    "#;

    assert!(compile(source).is_ok());
}

#[test]
fn impossible_inductive_arm_compiles_to_unreachable() {
    // The element is read at run time so the scrutinee stays runtime — a fully-constant vector would be folded whole by ANF's `evaluate` pass, and the pruned arm would never reach the stage this pins.
    let source = r#"
        use /std/{Nat, Bytes}
        induct Vec(T : Type) : (n : Nat) -> Type
        | nil() : (0)
        | cons(@m : Nat, x : T, xs : Vec(T)(m)) : (Nat/succ(m))
        end
        def first(@T : Type, @n : Nat, v : Vec(T)(Nat/succ(n))) -> T =>
            match v
            | cons(@j, x, xs) => x
            end;
        /std/Io/bind(/std/Io/Try/run(/std/Io/read(/std/Proc/stdin, 16)), (arrived) =>
            match arrived
            | success(bytes(b)) => /std/Io/bind(/std/Io/Try/run(/std/Io/write(/std/Proc/stdout, first(Vec/cons(b, Vec/nil())))), (_) => /std/Io/pure(()))
            | _ => /std/Io/pure(())
            end)
    "#;

    let (anf, cps) = compile_printed_stages(source).unwrap();

    assert!(
        anf.contains("unreachable"),
        "expected ANF output to contain unreachable, got {anf}",
    );
    assert!(
        cps.contains("unreachable"),
        "expected CPS output to contain unreachable, got {cps}",
    );
}

#[test]
fn omission_requires_a_definite_clash() {
    // An opaque index proves nothing: omitting nil at `Vec(T)(n)` is rejected with the explanation as the error.
    let opaque = r#"
        use /std/{Nat}
        induct Vec(T : Type) : (n : Nat) -> Type
        | nil() : (0)
        | cons(@m : Nat, x : T, xs : Vec(T)(m)) : (Nat/succ(m))
        end
        def f(@T : Type, @n : Nat, v : Vec(T)(n)) -> Nat =>
            match v
            | cons(@j, x, xs) => 1
            end;
        /std/Io/pure(())
    "#;
    let error = compile(opaque).unwrap_err();
    assert!(
        error.contains("not provably impossible"),
        "unexpected error: {error}"
    );

    // A binder forced twice keeps its arm mandatory only while the two forcings could still be one value. `same`'s target `(z, z)` constrains two positions with one binder, and at the *open* `Foo(a, b)` the forcings `z ↦ a` and `z ↦ b` neither convert nor clash, so the arm stays mandatory. The clash test decides this, not a blanket non-linearity refusal — no K through the back door either way — and the twice-forced literal pair below is the side where it decides.
    let open_forcing = r#"
        use /std/{Nat, Bytes}
        induct Foo : (x : Nat, y : Nat) -> Type
        | same(z : Nat) : (z, z)
        | diff() : (0, 1)
        end
        def f(a : Nat, b : Nat, q : Foo(a, b)) -> Bytes =>
            match q
            | diff() => /std/Str/to_bytes("d")
            end;
        /std/Io/pure(())
    "#;
    let error = compile(open_forcing).unwrap_err();
    assert!(
        error.contains("no arm matches `same(_)`"),
        "unexpected error: {error}"
    );

    // The same target at `Foo(3, 4)`, where the two forcings are literals that definitely clash, so the case is unreachable and the arm is excused. The two halves are one rule read from both sides, which is what keeps this test's name true: omission requires a *definite* clash, and an open pair is not one.
    let twice_forced = r#"
        use /std/{Nat, Bytes}
        induct Foo : (x : Nat, y : Nat) -> Type
        | same(z : Nat) : (z, z)
        | diff() : (0, 1)
        end
        def f(q : Foo(3, 4)) -> Bytes =>
            match q
            | diff() => /std/Str/to_bytes("d")
            end;
        /std/Io/pure(())
    "#;
    assert!(compile(twice_forced).is_ok());

    let prunes = r#"
        use /std/{Nat, Bytes}
        induct Foo : (x : Nat, y : Nat) -> Type
        | same(z : Nat) : (z, z)
        | diff() : (0, 1)
        end
        def g(q : Foo(5, 5)) -> Bytes =>
            match q
            | same(z) => /std/Str/to_bytes("s")
            end;
        def subject : /std/Bytes = g(Foo/same(5));
        /std/Io/pure(())
    "#;
    assert!(compile(prunes).is_ok());
}

#[test]
fn indexed_inductive_index_mismatch_is_rejected() {
    // A two-element vector annotated at length 3: the per-case target `Nat/succ(m)` propagates through conversion until the index clash surfaces as an ordinary type mismatch.
    let source = r#"
        use /std/{Nat}
        induct Vec(T : Type) : (n : Nat) -> Type
        | nil() : (0)
        | cons(@m : Nat, x : T, xs : Vec(T)(m)) : (Nat/succ(m))
        end
        def v : Vec(Nat)(3) = Vec/cons(10, Vec/cons(20, Vec/nil()));
        /std/Io/pure(())
    "#;

    let error = compile(source).unwrap_err();

    assert!(error.contains("type mismatch"), "unexpected error: {error}");
}

#[test]
fn indexed_inductive_targets_are_required_and_arity_checked() {
    // A case of an indexed inductive without its `: (...)` target is a parse error, as is a target whose arity differs from the head's index telescope, or a target on an unindexed inductive.
    let missing = r#"
        use /std/{Nat}
        induct Vec(T : Type) : (n : Nat) -> Type
        | nil()
        | cons(@m : Nat, x : T, xs : Vec(T)(m)) : (Nat/succ(m))
        end
        0
    "#;
    let error = missing.parse::<Entrypoint>().unwrap_err();
    assert!(
        format!("{error:?}").contains("states its index target"),
        "unexpected error: {error:?}"
    );

    let surplus = r#"
        use /std/{Nat}
        induct Pair(A : Type) : Type
        | pair(A, A) : (0)
        end
        0
    "#;
    let error = surplus.parse::<Entrypoint>().unwrap_err();
    assert!(
        format!("{error:?}").contains("declares no indices"),
        "unexpected error: {error:?}"
    );

    let arity = r#"
        use /std/{Nat}
        induct Vec(T : Type) : (n : Nat) -> Type
        | nil() : (0, 1)
        | cons(@m : Nat, x : T, xs : Vec(T)(m)) : (Nat/succ(m))
        end
        0
    "#;
    let error = arity.parse::<Entrypoint>().unwrap_err();
    assert!(
        format!("{error:?}").contains("indices the family `Vec` declares: 1"),
        "unexpected error: {error:?}"
    );
}

#[test]
fn payload_relying_on_implicit_insertion_is_rebuilt() {
    // The registry telescopes are rebuilt during module elaboration (indices while the inductive group's signatures are assumed, constructors once its bodies are defined), so a payload type relying on implicit-argument insertion — `Eq()(0, 1)` against `Eq`'s 3-ary type constructor — elaborates like any other type. Kept as `into_core` lowered it, it would survive under-applied and panic the `Telescope::open` arity assert the first time reduction met the registry copy.
    let payload = r#"
        induct Eq(@A : Type) : (x : A, y : A) -> Type
        | refl(z : A) : (z, z)
        end
        induct Box : Type
        | mk(p : Eq()(0, 1))
        end
        /std/Io/pure(())
    "#;
    assert!(typecheck(payload).is_ok());

    // Index types take the same path — and left lowered would panic even earlier, while the type-constructor binding itself elaborated (its body's `InductType` node checks against the index telescope).
    let index = r#"
        induct Eq(@A : Type) : (x : A, y : A) -> Type
        | refl(z : A) : (z, z)
        end
        induct Tag : (p : Eq()(0, 0)) -> Type
        | mk() : (Eq/refl(0))
        end
        /std/Io/pure(())
    "#;
    assert!(typecheck(index).is_ok());

    // End to end: construct and eliminate through the rebuilt registry — the match arm's binder is typed from the rebuilt payload type, and the whole program compiles to wasm.
    let through = r#"
        use /std/{Nat}
        induct Eq(@A : Type) : (x : A, y : A) -> Type
        | refl(z : A) : (z, z)
        end
        induct Box : Type
        | mk(p : Eq()(0, 0))
        end
        def b : Box = Box/mk(Eq/refl(0));
        def subject : /std/Nat = match b
        | mk(p) => 7
        end;
        /std/Io/pure(())
    "#;
    assert!(compile(through).is_ok());
}

#[test]
fn an_indexed_familys_type_takes_its_parameters_and_then_its_indices() {
    // The type-constructor binding is curried where the parameters end, so the family reports as a function of `T` returning a function of `n`, the way its header reads.
    let source = r#"
        use /std/{Nat}
        induct Vec(T : Type) : (n : Nat) -> Type
        | nil() : (0)
        | cons(@m : Nat, x : T, xs : Vec(T)(m)) : (m + 1)
        end
        def t : ? = Vec;
        /std/Io/pure(())
    "#;

    let error = compile(source).unwrap_err();

    assert!(
        error.contains("`(T: Type) -> (n: Nat) -> Type` inferred"),
        "unexpected error: {error}"
    );
}

#[test]
fn an_indexed_family_at_its_parameters_is_a_family_of_its_own() {
    // `Vec(Nat)` is the family `(Nat) -> Type` without a lambda around it, so it stands where one is expected and applies to an index later.
    let source = r#"
        use /std/{Nat}
        induct Vec(T : Type) : (n : Nat) -> Type
        | nil() : (0)
        | cons(@m : Nat, x : T, xs : Vec(T)(m)) : (m + 1)
        end
        def family : (Nat) -> Type = Vec(Nat);
        def v : family(1) = Vec/cons(7, Vec/nil());
        /std/Io/pure(())
    "#;

    assert!(compile(source).is_ok());
}

#[test]
fn an_indexed_family_applied_in_one_call_is_refused() {
    // One call fills one parameter list: the parameter's list takes one argument, and the index belongs to the next call.
    let source = r#"
        use /std/{Nat}
        induct Vec(T : Type) : (n : Nat) -> Type
        | nil() : (0)
        | cons(@m : Nat, x : T, xs : Vec(T)(m)) : (m + 1)
        end
        def v : Vec(Nat, 0) = Vec/nil();
        /std/Io/pure(())
    "#;

    let error = compile(source).unwrap_err();

    assert!(
        error.contains("written: 2\n│  `Vec` takes 1 argument"),
        "unexpected error: {error}"
    );
}

#[test]
fn a_familys_implicit_parameters_still_take_a_call_of_their_own() {
    // `Eq`'s `@A` is a parameter list of its own ahead of its indices, so a use writes its call — empty, or supplying `@A` — and the indices in the next. One call carrying both is refused.
    let accepted = r#"
        use /std/{Nat, Eq}
        def a : Eq()(0, 0) = Eq/refl();
        def b : Eq(@Nat)(0, 0) = Eq/refl();
        /std/Io/pure(())
    "#;
    assert!(compile(accepted).is_ok());

    let refused = r#"
        use /std/{Nat, Eq}
        def a : Eq(0, 0) = Eq/refl();
        /std/Io/pure(())
    "#;
    let error = compile(refused).unwrap_err();
    assert!(
        error.contains("written: 2\n│  `Eq` takes 0 arguments"),
        "unexpected error: {error}"
    );
}

/// Whether `term` holds a lambda applied, anywhere in it.
fn applies_a_lambda(term: &Term) -> bool {
    matches!(&**term, Subterm::Apply(apply) if matches!(&*apply.head, Subterm::Func(_)))
        || (**term).any_term(&mut |held| applies_a_lambda(held))
}

/// A member of a nominal item called in full is stored as its node where a parameter of its family is among the arguments, bound around the case that writes the call: no term of the unit applies the lambda the family is short of its indices.
#[test]
fn a_member_called_under_its_familys_parameter_is_stored_as_its_node() {
    let unit = unit_of(
        "use /std/{List}

pub induct Among(@T: Type): (T, List(T)) -> pub Prop
| here(@x: T, @l: List(T)): (x, [x, ..l])
| there(@x: T, @y: T, @l: List(T), rest: Among()(x, l)): (x, [y, ..l])
end
",
    );

    let mut applied = false;
    for item in unit.core().items.iter() {
        item.each_term(|term| applied |= applies_a_lambda(term));
    }
    assert!(!applied, "a term of the unit applies a lambda");
}

/// How many matches on a constructor written out the declarations of `source` hold, in their types, their values and the goals of their matches.
fn matches_on_a_constructor(source: &str) -> usize {
    let unit = unit_of(source);
    let mut found = 0;
    for item in &unit.core().items {
        item.each_term(|term| {
            term.walk(
                &mut found,
                |found, term| {
                    if let Subterm::Match(Match { head, .. }) = &**term
                        && matches!(&**head, Subterm::Variant(_))
                    {
                        *found += 1;
                    }
                    Enter::Descend
                },
                |_, _, _| (),
            );
        });
    }

    found
}

/// A goal that matches on the scrutinee is held in each arm as what it is at the arm's case, so a match inside the arm restates no decision the case has made.
#[test]
fn a_goal_that_matches_on_the_scrutinee_is_held_at_each_case() {
    assert_eq!(
        matches_on_a_constructor(
            r#"
use /std/{Nat, Eq}

pub induct Side: pub Type
| left()
| right()
end

pub def level(a: Side, b: Side) -> Eq()(
    match a | left() => 0 | right() => 0 end,
    match b | left() => 0 | right() => 0 end,
) =>
    match a
    | left() => match b | left() => Eq/refl() | right() => Eq/refl() end
    | right() => match b | left() => Eq/refl() | right() => Eq/refl() end
    end;
"#
        ),
        0
    );
}

/// The laws a derivation writes of an order match both values on every constructor under goals that do the same, and hold a comparison at two constructors as its answer: restated in each arm, they were the cube of the constructors.
#[test]
fn a_derived_orders_laws_hold_no_comparison_a_case_has_decided() {
    assert_eq!(
        matches_on_a_constructor(
            r#"
use /std/{Nat}
use /std/ops/{Eql, Cmp, Ord}

pub induct Side: pub Type
| left()
| middle(Nat)
| right()
end

satisfy Eql(Side) { .. }

satisfy Eql/Lawful(Side) { .. }

satisfy Cmp(Side) { .. }
satisfy Ord(Side) { .. }

satisfy Ord/Lawful(Side) { .. }
"#
        ),
        0
    );
}

/// How many arms the matches on an inductive value hold in the declarations of `source`, in their types, their values and the goals of their matches.
fn arms_on_an_inductive(source: &str) -> usize {
    let unit = unit_of(source);
    let mut found = 0;
    for item in &unit.core().items {
        item.each_term(|term| {
            term.walk(
                &mut found,
                |found, term| {
                    if let Subterm::Match(Match {
                        cases: Cases::Induct { cases, .. },
                        ..
                    }) = &**term
                    {
                        *found += cases.len();
                    }
                    Enter::Descend
                },
                |_, _, _| (),
            );
        });
    }

    found
}

/// An enumeration's key is proved through its cases' positions, so its law holds an arm for each case and none for a pair of them: twice the cases add about twice the arms, where an arm a pair adds near four times.
#[test]
fn a_derived_key_of_an_enumeration_holds_no_arm_for_a_pair_of_cases() {
    let arms = |cases: usize| {
        let cases = (0..cases)
            .map(|case| fill!("| k${case}()", case))
            .collect::<Vec<_>>()
            .join("\n");
        let ordered = fill!(
            r#"
use /std/{Hash}
use /std/ops/{Eql, Cmp, Ord}

pub induct Case: pub Type
${cases}
end

satisfy Eql(Case) { .. }

satisfy Eql/Lawful(Case) { .. }

satisfy Cmp(Case) { .. }
satisfy Ord(Case) { .. }

satisfy Ord/Lawful(Case) { .. }

satisfy Hash(Case) { .. }
"#,
            cases
        );
        let keyed = fill!("${ordered}\nsatisfy Hash/Key(Case) { .. }\n", ordered);

        arms_on_an_inductive(&keyed) - arms_on_an_inductive(&ordered)
    };
    let (fewer, more) = (arms(6), arms(12));

    assert!(
        0 < fewer && 2 * more < 5 * fewer,
        "{more} arms for twelve cases and {fewer} for six"
    );
}
