//! What the hierarchy admits and what it refuses: cumulativity, two sorts no inversion sets apart, one declaration at two levels, the shapes Girard's, Hurkens' and Russell's paradoxes take, and the two honest programs that meet the refusal with their remedies.

use {super::test_support::*, crate::test_support::*, curios_common::fill};

// `Unit` is an ordinary level-0 type, and storing it in `Box` requires it where a higher level is expected. Cumulativity is what admits this, and it is the reason a declaration whose level is determined can be minimized rather than generalized — the lower level is usable wherever a higher one is required.
#[test]
fn cumulativity_admits_a_lower_universe_where_a_higher_is_required() {
    let source = r#"
        use /std/{Str}
        induct Unit : pub Type
        | only()
        end
        induct Box : pub Type
        | wrap(Type)
        end
        def boxed : Box = Box/wrap(Unit);
        match boxed | wrap(_) => /std/print("stored") end
        "#;

    assert_eq!(run(source), b"stored");
}

// Two sorts at two levels a declaration generalizes are one sort at every instance that states one level for both, so no inversion sets them apart. `apart` holds `Type.{u}` and `Type.{v}` under one equation; read as a clash of two constructors, its arm-less elimination would be admitted at every instance, and the one at `u = v` applied to `Eq/refl()` would be a closed inhabitant of `False`. The unifier both checkers share reads a sort as no constructor form and refuses the position, so the arm stays mandatory.
#[test]
fn two_sorts_apart_in_a_level_are_not_set_apart_by_inversion() {
    let source = r#"
        use /std/{Eq}
        use /std/Bool/{False}

        def apart(p: Eq()(Type, Type)) -> False => match p end;

        /std/print("FORGED")
        "#;

    let report = error(source);
    assert!(
        report.contains("no arm matches `refl()`")
            && report.contains("its indices are not provably impossible at the scrutinee's"),
        "{report}"
    );
}

// One polymorphic declaration instantiated at two distinct levels in a single program: `pick(42)` chooses `A := Nat` (level 0), while `pick(Nat)` chooses `A := Type` (level 1). A declaration monomorphized to either level cannot serve both, so this is the direct guard on minimizing result-only levels — that change must not reach a level a use site genuinely chooses.
#[test]
fn one_declaration_serves_two_universe_levels() {
    let source = r#"
        use /std/{Nat, Str}
        def pick(@A : Type, x : A) -> A => x;
        def small : Nat = pick(7);
        def large : Type = pick(Nat);
        /std/print("both")
        "#;

    assert_eq!(run(source), b"both");
}

/// A type that quantifies over a type and answers a double powerset of it — the carrier Hurkens' form of Girard's paradox is stated over — with `tau`, the half of the paradox that stratifies. `U` answers a type, so the levels its body holds are its callers': the one `X` ranges over and the one each of its four powersets answers at.
const A_TYPE_QUANTIFYING_OVER_TYPES: &str = r#"
    def Pow(A: Type) -> Type => (A) -> Type;
    def U: Type = (X: Type, f: (Pow(Pow(X))) -> X) -> Pow(Pow(X));
    def tau(t: Pow(Pow(U))) -> U => (X, f) => (p) => t((x) => p(f(x(X, f))));
    "#;

// `s(U, f)` instantiates the `X` an instance of `U` binds at an instance of `U` below it, and `sigma`, the self-application Girard's paradox needs, does the same with `tau`. Both are typed: the two instances are two types, one a level under the other, and nothing here asks them to be one. The count is what says `U`'s levels are its callers', without which the instance below would not exist.
#[test]
fn a_type_quantifying_over_types_is_instantiated_at_an_instance_of_itself_below_it() {
    let source = format!(
        r#"{A_TYPE_QUANTIFYING_OVER_TYPES}
        def at_itself(s: U, f: (Pow(Pow(U))) -> U) -> Pow(Pow(U)) => s(U, f);
        def sigma(s: U) -> Pow(Pow(U)) => s(U, tau);
        /std/print("stratified")
        "#
    );

    let parameters = universe_parameters(&source);
    assert_eq!(
        parameters.get("/U"),
        Some(&5),
        "the carrier stopped taking the levels its body holds, so no instance of it sits below another: {parameters:?}",
    );
    assert_eq!(run(&source), b"stratified");
}

// The paradox's own shape: it needs `sigma`'s argument and the `U` it answers over to be one type, which `omega` asks by applying `p`, a predicate over the instance below, to `x`, an inhabitant of the instance above. That is the instance below asked to be the one above it, and it is refused. The hierarchy does not make the self-application unspellable; it makes the loop ill-typed, and the diagnostic names the rule and the declaration, since a fixture that accepted any error would pass on a program broken some other way.
#[test]
fn the_self_application_girards_paradox_needs_is_refused_at_one_instance() {
    let source = format!(
        r#"{A_TYPE_QUANTIFYING_OVER_TYPES}
        def sigma(s: U) -> Pow(Pow(U)) => s(U, tau);
        def omega(x: U, p: Pow(U)) -> Type => (h: sigma(x)(p)) -> p(x);
        /std/print("no")
        "#
    );

    let message = error(&source);
    assert!(message.contains(HELD), "got: {message}");
    assert!(message.contains("def omega(x: U"), "got: {message}");
}

// The control, differing in the last declaration alone: the same `s` instantiated at a type its caller supplies. `A`'s level is held to the one `X` ranges over, which is satisfiable — what the refusal above rests on is the self-instantiation at one instance, not the quantifier.
#[test]
fn the_same_quantifier_instantiates_at_a_type_below_it() {
    let source = format!(
        r#"{A_TYPE_QUANTIFYING_OVER_TYPES}
        def sigma_at(s: U, A: Type, f: (Pow(Pow(A))) -> A) -> Pow(Pow(A)) => s(A, f);
        /std/print("stratified")
        "#
    );

    assert_eq!(run(&source), b"stratified");
}

// Russell's paradox through a large inductive, the route Girard's takes by a large elimination: `V` holds a set of the values of any type, so `Regular`, the sets that are no member of themselves, is a type of `V`s, and `R` would be the set of them, a member of itself exactly where it is not. `V` holds a type, so it sits a level above every type it holds, and `V/set(Regular, …)` asks `Regular`, which holds a `V`, to be one of them.
#[test]
fn the_set_of_the_sets_that_are_not_members_of_themselves_is_refused() {
    let message = error(
        r#"
        use /std/{Eq}
        use /std/Bool/{False}

        induct V: Type
        | set(A: Type, f: (A) -> V)
        end

        def Member(x: V, y: V) -> Type => match y | set(A, f) => {a: A, p: Eq()(f(a), x)} end;

        def Regular: Type = {x: V, h: (Member(x, x)) -> False};

        def R: V = V/set(Regular, (r) => r.x);

        /std/print("no")
        "#,
    );

    assert!(message.contains(HELD), "got: {message}");
    assert!(
        message.contains("def R: V = V/set(Regular"),
        "got: {message}"
    );
}

// The control: the same `V` holds sets of types below it, the empty set and the set of it, so what the refusal above rests on is the self-membership and not the family.
#[test]
fn a_set_of_the_values_of_a_type_below_its_family_is_admitted() {
    let source = r#"
        use /std/{Nat}

        induct V: Type
        | set(A: Type, f: (A) -> V)
        end

        induct Void: Type
        end

        def empty: V = V/set(Void, (v) => match v end);
        def singleton: V = V/set(Nat, (_) => empty);

        /std/print("stratified")
        "#;

    assert_eq!(run(source), b"stratified");
}

// Hurkens' route through an impredicative pair: a strong sum of a proposition and its proof that was itself a proposition would be one of the propositions it packs, the carrier Girard's paradox needs one sort down. A record holding `Prop` holds a type, so it is a type a level above the propositions it ranges over, and is refused where a proposition is asked for.
#[test]
fn a_pair_of_a_proposition_and_its_proof_is_no_proposition() {
    let message = error(
        r#"
        def Packed: Prop = {P: Prop, p: P};

        /std/print("no")
        "#,
    );

    assert!(message.contains("inferred: `Type`"), "got: {message}");
    assert!(message.contains("expected: `Prop`"), "got: {message}");
    assert!(
        message.contains("def Packed: Prop = {P: Prop, p: P};"),
        "got: {message}"
    );
}

// The control: the same pair is a type, and packs a proposition below it.
#[test]
fn a_pair_of_a_proposition_and_its_proof_is_a_type() {
    let source = r#"
        use /std/Bool/{True}

        def Packed: Type = {P: Prop, p: P};
        def packed: Packed = (True, True/qed());

        /std/print("packed")
        "#;

    assert_eq!(run(source), b"packed");
}

/// What every such refusal says of a type.
const HELD: &str = "here a type would have to be one of the types it ranges over";

/// What one through a local definition says to write, and one through a recursion's own call.
const TO_THE_TOP: &str = "declare it at the top level, where each use has a `Type` of its own";
const OUTSIDE: &str = "a call that needs another goes to a function declared outside the recursion";

/// The local definition the programs below hold, as it stands in each.
const LOCAL: &str = "            let id(@A: Type, x: A) -> A => x;";

// **An honest program that reaches the refusal, and what the message owes it.** Two surface programs do: a *local* polymorphic definition applied to itself, and a recursive call at a level above its group's own. Neither is a paradox — the top-level twin of the first is admitted below, and stratification is what refuses them — so each is a program a user can write by accident and has no way to annotate out of, levels having no syntax.
//
// What these assert is therefore the *advice* rather than the refusal alone. A raw constraint such as `?u784+1 ≤ ?u784` gives a reader nothing to do, so the message names no level: it says what a type would have to be, stands at what its reader is to move, and says what to write instead.
#[test]
fn a_local_polymorphic_definition_applied_to_itself_is_refused_with_its_remedy() {
    let source = r#"
        use /std/{Nat}

        def self_applied: (@A: Type, x: A) -> A =
            let id(@A: Type, x: A) -> A => x;
            id(id);

        /std/print(Nat/to_str(self_applied(1)))
        "#;

    let message = error(source);
    assert!(message.contains(HELD), "{message}");
    assert!(
        message.contains("each written `Type` is its own, and holds no type built from itself"),
        "{message}"
    );
    assert!(
        !message.contains("?u") && !message.contains("universe"),
        "the message speaks of what its reader never wrote:\n{message}"
    );
    assert!(
        message.contains(TO_THE_TOP),
        "the message says what to write instead:\n{message}"
    );
    // The level on the cycle is the local definition's, and no call of a group's own member is on it: the group's remedy is no remedy here.
    assert!(
        !message.contains(OUTSIDE),
        "the message states only the remedy its cycle holds:\n{message}"
    );
    assert!(
        message.contains(&caret_under(LOCAL, "Type", 0)),
        "the report stands at the local definition's level, and not at the one it was joined to:\n{message}"
    );
}

// The level on the cycle is one the argument's type and the local definition were held at together, and only the local definition's is one a reader can move: the remedy is told of it whichever of the two the solver kept.
#[test]
fn a_local_definition_a_parameter_ties_to_itself_is_refused_with_its_remedy() {
    let source = r#"
        use /std/{Nat}

        def taken(f: (@A: Type, x: A) -> A) -> Nat => 0;
        def used() -> Nat =>
            let id(@A: Type, x: A) -> A => x;
            taken(id(id));

        /std/print(Nat/to_str(used()))
        "#;

    let message = error(source);
    assert!(
        message.contains(TO_THE_TOP) && message.contains(&caret_under(LOCAL, "Type", 0)),
        "the message says what to write instead, at the local definition:\n{message}"
    );
}

// The levels the conflict was raised over are the call's own, which no source wrote, and are one through the local definition's level alone: moving it is what ends the conflict, and the remedy is told of it.
#[test]
fn a_local_definition_that_makes_two_levels_one_is_refused_with_its_remedy() {
    let message = error(&fill!(
        r#"
        use /std/{Nat}

        def applied(f: (@A: Type, x: A) -> A, g: (@B: Type, y: B) -> B) -> Nat =>
            let _one = g(f);
            0;
        def used() -> Nat =>
${LOCAL}
            applied(id, id);

        /std/print(Nat/to_str(used()))
        "#,
        LOCAL
    ));

    assert!(
        message.contains(TO_THE_TOP) && message.contains(&caret_under(LOCAL, "Type", 0)),
        "the message says what to write instead, at the local definition:\n{message}"
    );
}

// Two parameters are one through a local definition that shares a list with each, and the call that hands the one to the other is where that cannot be. The report stands at the definition, which is what its reader moves, and holds the call's argument as a place of its own: said as a line of the report, the slot would read as the definition's.
#[test]
fn a_local_definition_that_makes_two_parameters_one_is_refused_with_its_remedy() {
    const ASKED: &str = "            let _both = h(k);";
    let message = error(&fill!(
        r#"
        use /std/{Nat}

        def used(h: (@A: Type, x: A) -> A, k: (@A: Type, x: A) -> A) -> Nat =>
${LOCAL}
            let _one = [h, id];
            let _two = [k, id];
${ASKED}
            0;

        /std/print(Nat/to_str(used((x) => x, (x) => x)))
        "#,
        LOCAL,
        ASKED
    ));

    assert!(
        message.contains(TO_THE_TOP) && message.contains(&caret_under(LOCAL, "Type", 0)),
        "the message says what to write instead, at the local definition:\n{message}"
    );
    assert!(
        message.contains("asked for here, checked as `x`, the 1st argument of `h`")
            && message.contains(&caret_under(
                ASKED,
                "k",
                ASKED.find("(k").expect("the call")
            )),
        "the call's argument is a place of its own:\n{message}"
    );
}

// A local definition whose level only equals the one on the cycle is not told to be moved, which would leave the conflict standing: `g` is what is applied to itself, and `id` shares a list with it, on either side.
#[test]
fn a_conflict_beside_a_local_definition_states_no_remedy_of_it() {
    const ASKED: &str = "            let k = g(g);";
    for held in ["g, id", "id, g"] {
        let message = error(&fill!(
            r#"
        use /std/{Nat, List}

        def used(g: (@A: Type, x: A) -> A) -> Nat =>
${LOCAL}
            let both: List((@A: Type, x: A) -> A) = [${held}];
${ASKED}
            List/length(both);

        /std/print(Nat/to_str(used((x) => x)))
        "#,
            LOCAL,
            held,
            ASKED
        ));

        assert!(message.contains(HELD), "{held}: {message}");
        assert!(
            !message.contains(TO_THE_TOP) && !message.contains(LOCAL.trim()),
            "the report speaks of a definition its cycle does not hold, `[{held}]`:\n{message}"
        );
        // The call hands `g` to itself through an `@A` nobody wrote, and is where the conflict is told.
        assert!(
            message.contains("checked as `x`, the 1st argument of `g`")
                && message.contains(&caret_under(
                    ASKED,
                    "g",
                    ASKED.find("(g").expect("the call")
                )),
            "the report stands at the argument, `[{held}]`:\n{message}"
        );
    }
}

// The control, and the reason the refusal above is about *locality* rather than about self-application: hoisted to the top level, `id` generalizes over the level its interface carries, the two occurrences instantiate it at their own, and the program runs.
#[test]
fn the_same_definition_at_the_top_level_is_admitted() {
    let source = r#"
        use /std/{Nat}

        def id(@A: Type, x: A) -> A => x;
        def self_applied: (@A: Type, x: A) -> A = id(id);

        /std/print(Nat/to_str(self_applied(1)))
        "#;

    assert_eq!(run(source), b"1");
}

// The second shape: a recursive call at a level above its group's own. `depth` calls itself at `A := Type`, and a group is monomorphic in its universes, so the call needs the group's own level strictly above itself. The remedy clause names that case too — there is no annotation, and what the sibling needs has to be a declaration apart from the one needing it.
#[test]
fn a_recursive_call_a_level_above_its_group_is_refused_with_its_remedy() {
    let source = r#"
        use /std/{Nat}

        def depth(@A: Type, n: Nat, x: A) -> Nat =>
            match n | 0 => 0 | k + 1 => depth(@Type, k, A) + 1 end;

        /std/print(Nat/to_str(depth(0, 1)))
        "#;

    let message = error(source);
    assert!(message.contains(HELD), "{message}");
    assert!(
        message.contains("a recursion has one `Type` for all its calls to itself")
            && message.contains(OUTSIDE),
        "the message names the group rule and what to write instead:\n{message}"
    );
    // The call on the cycle is the member's own, by the slot it fills; no local definition's level is on it.
    assert!(
        message.contains("checked as `A`, the 1st `@` argument of `depth`")
            && !message.contains(TO_THE_TOP),
        "the message names the slot and states only its own remedy:\n{message}"
    );
}

// **A group's own levels are constrained by its own recursion, and the certifier has to read that.** A member used at a type one level up — `pick(@Type, …)` for `pick(@A: Type, …)` — needs `1 ≤ u` of the group's instance, a group being monomorphic in its universes. The elaborator records exactly that in the scheme, and the certifier's entailment reaches the hypotheses before it decides a level's constant part structurally, since a parameter bounds no constant until something assumes it does.
//
// Both spellings are here because the two-member group is incidental: the same demand raised inside one self-recursive member refuses identically, so what the rule turns on is the group instance rather than the sibling.
#[test]
fn a_group_member_used_a_level_above_its_own_certifies() {
    let source = r#"
        use /std/{Nat}

        def pick(@A: Type, n: Nat, x: A) -> Nat =>
            match n | 0 => 1 | k + 1 => other(k) end;
        def other(n: Nat) -> Nat =>
            match n | 0 => 1 | k + 1 => pick(k, Nat) end;

        /std/print(Nat/to_str(other(1)))
        "#;

    assert_eq!(run(source), b"1");
}

#[test]
fn a_self_recursive_call_a_level_above_its_own_certifies() {
    let source = r#"
        use /std/{Nat}

        def depth(@A: Type, n: Nat, x: A) -> Nat =>
            match n | 0 => 0 | k + 1 => depth(@Type, k, Nat) end;

        /std/print(Nat/to_str(depth(0, 1)))
        "#;

    assert_eq!(run(source), b"0");
}

/// The caret line a report places under `written`, where it stands in `line` of the source.
fn caret_under(line: &str, written: &str, from: usize) -> String {
    let column = from + line[from..].find(written).expect("the line writes it");

    format!(
        "│    │ {}{}\n",
        " ".repeat(column),
        "^".repeat(written.len())
    )
}

// **A conflict a scheme's bound closes names the declaration instantiated, at a use of it.** `lt` holds the level of its first argument's type under its second's domain, a bound its scheme states and no term of `bad` writes. Restated at a use with no place and no name, it left the report wherever else on the cycle carried a position, saying nothing of `lt`.
#[test]
fn a_conflict_a_schemes_bound_closes_names_the_declaration_instantiated() {
    const BAD: &str = "        def bad(H: (Type) -> Type) -> Type => lt(H, H);";
    let source = format!(
        r#"
        def tie(@T: Type, _: T) -> Type => T;
        def lt(F: (Type) -> Type, G: (Type) -> Type) -> Type => G(tie(F));
{BAD}
        /std/print("no")
        "#
    );

    let message = error(&source);
    assert!(message.contains(HELD), "{message}");
    assert!(
        message.contains("asked for by how `lt` is declared, at the types it is used at here"),
        "the message names whose bound the cycle runs through:\n{message}"
    );
    assert!(
        message.contains(&caret_under(BAD, "lt", 0)),
        "the report stands at the use:\n{message}"
    );
}

// Two uses whose bounds close the cycle between them, with no other constraint on it: a function's domains are equated by assignment, which raises none. The report stands at one use and holds the other as a place of its own, where it stood at the label of `bad` and named neither.
#[test]
fn a_conflict_two_uses_close_alone_stands_at_one_and_notes_the_other() {
    const BAD: &str = "        def bad: Type = let p = P; let q = Q; {lt(p, q), lt(q, p)};";
    let source = format!(
        r#"
        def tie(@T: Type, _: T) -> Type => T;
        def lt(F: (Type) -> Type, G: (Type) -> Type) -> Type => G(tie(F));
        def P(A: Type) -> Type => A;
        def Q(A: Type) -> Type => A;
{BAD}
        /std/print("no")
        "#
    );

    let message = error(&source);
    assert!(
        message.contains("asked for by how `lt` is declared, at the types it is used at here"),
        "{message}"
    );
    let first = caret_under(BAD, "lt", 0);
    let second = caret_under(BAD, "lt", BAD.find("lt(q").expect("the second use"));
    // The other use stands first, closed by what stands there, and the report's own after it.
    let (note, report) = message
        .split_once("`lt` is used here")
        .unwrap_or_else(|| panic!("the other use is a place of its own:\n{message}"));
    assert!(
        report.contains(&first),
        "the report stands at one use:\n{message}"
    );
    assert!(
        note.contains(&second),
        "the note stands at the other:\n{message}"
    );
}

/// The declarations the conflicts below are closed over: `coerce` holds its first argument's level to its second's domain's, and `tie` holds its argument's type at the level it answers.
const TIED: &str = r#"
        def coerce(A: Type, F: (Type) -> Type) -> Type => F(A);
        def tie(@T: Type, x: T) -> Type => T;
"#;

// **A conflict an argument closes names the parameter the argument was checked as.** `coerce` states no bound in its scheme, the level `A` and `F`'s domain share being one by assignment, so what is on the cycle is `tie(G)` held under `A`'s sort: the report stands there and says whose parameter that is. No local definition's level and no call of a group's own member is on the cycle, so neither remedy is stated.
#[test]
fn a_conflict_an_argument_closes_names_the_parameter_it_was_checked_as() {
    const BAD: &str = "        def bad(G: (Type) -> Type) -> Type => coerce(tie(G), G);";
    let message = error(&format!("{TIED}{BAD}\n        /std/print(\"no\")\n"));

    assert!(
        message.contains("checked as `A`, the 1st argument of `coerce`"),
        "the message names the parameter:\n{message}"
    );
    assert!(
        message.contains(&caret_under(BAD, "tie(G)", 0)),
        "the report stands at the argument:\n{message}"
    );
    assert!(
        !message.contains(TO_THE_TOP) && !message.contains(OUTSIDE),
        "the message states no remedy its cycle does not hold:\n{message}"
    );
}

// A conflict that runs through propositions alone is told of them: `A` ranges over every proposition a `Prop` holds, and would be one of those.
#[test]
fn a_conflict_among_propositions_is_told_of_a_proposition() {
    let message = error(
        r#"
        def A: Prop = (P: Prop) -> (P) -> P;
        def delta(x: A) -> A => x(A)(x);

        /std/print("no")
        "#,
    );

    assert!(
        message.contains("proposition held in itself")
            && message.contains(
                "here a proposition would have to be one of the propositions it ranges over"
            )
            && message.contains(
                "each written `Prop` is its own, and holds no proposition built from itself"
            ),
        "{message}"
    );
}

// The parameter travels with the type the argument is checked at, into an arm of a `match` the argument is, closing the conflict where it stands.
#[test]
fn a_conflict_closed_in_an_arm_of_an_argument_names_the_parameter() {
    let message = error(&format!(
        "{TIED}        def bad(b: /std/Bool, G: (Type) -> Type) -> Type => coerce(match b | true => tie(G) | false => /std/Nat end, G);\n        /std/print(\"no\")\n"
    ));
    assert!(
        message.contains("checked as `A`, the 1st argument of `coerce`"),
        "the message names the parameter:\n{message}"
    );
}

// A call inside an argument checks its own argument as its own parameter, and both slots tie the levels on the cycle: each is named, the innermost where the report stands.
#[test]
fn a_conflict_through_a_call_inside_an_argument_names_each_parameter() {
    let message = error(&format!(
        "{TIED}        def id(@X: Type, x: X) -> X => x;\n        def bad(G: (Type) -> Type) -> Type => coerce(id(tie(G)), G);\n        /std/print(\"no\")\n"
    ));

    assert!(
        message.contains("checked as `x`, the 1st argument of `id`")
            && message.contains("checked as `A`, the 1st argument of `coerce`"),
        "the message names both parameters:\n{message}"
    );
}

// An argument whose check waits until a later argument decides its type raises its constraint when the parked check is retried, and the constraint keeps the parameter.
#[test]
fn a_conflict_an_argument_closes_after_it_waited_names_the_parameter() {
    let message = error(
        r#"
        def pick(@F: (Type) -> Type, a: F(/std/Nat), k: (X: Type) -> F(X)) -> F(/std/Nat) => a;
        def tie(@T: Type, x: T) -> Type => T;
        def take(A: Type, F: (Type) -> Type) -> Type => F(A);
        def bad(G: (Type) -> Type) -> Type => take(pick(tie(G), (X) => X), G);
        /std/print("no")
        "#,
    );

    assert!(
        message.contains("checked as `a`, the 1st argument of `pick`"),
        "the message names the parameter the argument waited at:\n{message}"
    );
}

// A type read off a list of types, or folded out of a list, sits at the sort its operation produces, so a term checked at one is classified where the certifier types it: `Head`'s accessor states its result as the head of a list of types, and `keep` its parameter as a type a fold computes. The certifier's lookup classified only a type former, and refused both where the elaborator had admitted them.
#[test]
fn a_type_read_off_a_list_or_a_fold_is_classified_at_its_sort() {
    let source = r#"
        use /std/{List, Nat}
        use /std/Bool/{Holds}

        pub struct Head(ts: List(Type), h: Holds(0 < List/length(ts))): Type {
            value: List/get(ts, 0, @h),
        }

        pub def value(ts: List(Type), h: Holds(0 < List/length(ts)), head: Head(ts, h)) -> List/get(ts, 0, @h) =>
            head.value;

        pub def Folded(xs: List(Nat)) -> Type => List/fold(xs, Nat, (_, acc: Type) => acc);
        pub def keep(xs: List(Nat), x: Folded(xs)) -> Folded(xs) => x;

        /std/print("classified")
        "#;

    assert_eq!(run(source), b"classified");
}

// An arm's solution for an outer variable has the variable's own type: `X` is checked at `Code`'s index `Type` by subsumption, so it sits at a level of its own, and the case target `Type` it is solved to inhabits the level above that target's. The solution needs that level below `X`'s, which the declaration's levels are inferred to state, so `f`'s arm reads `x` at the target and `f2`'s reads it as a type, and the certifier, deciding under the stated scheme, takes the same solution. Solved with no such relation, the certifier's substitution was ill-typed and it refused `f` where the elaborator admitted it.
#[test]
fn an_arms_solution_has_its_variables_own_type() {
    let source = r#"
        induct Code: (Type) -> Type
        | big(): (Type)
        end

        def id(@A: Type, a: A) -> A => a;
        pub def f(X: Type, c: Code(X), x: X) -> X => match c | big() => id(@X, x) end;
        pub def f2(X: Type, c: Code(X), x: X) -> Type => match c | big() => {x} end;

        /std/print("solved")
        "#;

    assert_eq!(run(source), b"solved");
}

// A variable that is a function into types is checked at `Code`'s index by its answer's level, so it sits at a level of its own as a bare type does, and so does a field: the value an arm solves either to needs its answer held below that level, or the certifier types the solution a level apart from what the elaborator read it at.
#[test]
fn a_match_settles_a_variable_and_a_field_that_are_functions_into_types() {
    let source = r#"
        use /std/{Nat, Eq}

        induct Code: ((Nat) -> Type) -> Type
        | big(): ((_) => Type)
        end

        induct Pair: ((Nat, Nat) -> Type) -> Type
        | wide(): ((_, _) => Type)
        end

        induct Same: ((Type) -> Type) -> Type
        | same(): ((A) => A)
        end

        struct Fam: Type { F: (Nat) -> Type, v: F(0) }

        def id(@A: Type, a: A) -> A => a;
        pub def one(X: (Nat) -> Type, c: Code(X), x: X(0)) -> X(0) =>
            match c | big() => id(@X(0), x) end;
        pub def two(X: (Nat, Nat) -> Type, c: Pair(X), x: X(0, 0)) -> X(0, 0) =>
            match c | wide() => id(@X(0, 0), x) end;
        pub def held(X: (Type) -> Type, c: Same(X), x: X(Nat)) -> Nat => match c | same() => x end;
        pub def field(a: Fam, e: Eq()(a.F, (_) => Type)) -> a.F(0) =>
            let refl() = e;
            Nat;

        /std/print(Nat/to_str(held((A) => A, Same/same(), 3)))
        "#;

    assert_eq!(run(source), b"3");
}
