//! Variance of a family's universe levels: which instances the walk compares at a level and which it treats as one, what the walk files of each level, and a carried vector held to what the walk would file.

use {super::test_support::*, crate::*, curios_common::fill, curios_core::Global};

/// `, variances = [...]` where a declaration carries `variances`, and nothing where it carries none.
fn carried(variances: &[&str]) -> String {
    match variances {
        [] => String::new(),
        _ => format!(", variances = [{}]", variances.join(", ")),
    }
}

/// `Wrap.{u}(A : Type u) : Type u | wrap(a : A)`, carrying `variances`: the level types the parameter and nothing the family holds.
fn wrap(variances: &[&str]) -> String {
    let carried = carried(variances);

    fill!(
        "#{universe_context = {parameter_count = 1}${carried}}\ninduct /Wrap(A: #{level = u} Type): pub #{level = u} Type\n| wrap(a: A)\nend\n",
        carried
    )
}

/// `Box.{u} : Type (u + 1) | box(T : ${payload})`, carrying `variances`: the level is held by what the payload holds.
fn boxed(variances: &[&str], payload: &str) -> String {
    let carried = carried(variances);

    fill!(
        "#{universe_context = {parameter_count = 1}${carried}}\ninduct /Box: pub #{level = u + 1} Type\n| box(T: ${payload})\nend\n",
        carried,
        payload
    )
}

/// [`boxed`] at `Type u`, the payload that holds its level outright.
fn holding(variances: &[&str]) -> String {
    boxed(variances, "#{level = u} Type")
}

/// `coerce : (x : family.{from}${arguments}) -> family.{to}${arguments} = (x) => x`, an occurrence of `family`, a node of `node`, read back at another instance.
fn coercion(node: &str, family: &str, arguments: &str, from: &str, to: &str) -> String {
    fill!(
        r#"
let /coerce: (x: #{node = ${node}, universes = {levels = [${from}]}} /${family}${arguments}) ->
    #{node = ${node}, universes = {levels = [${to}]}}
    /${family}${arguments} =
    (x: #{node = ${node}, universes = {levels = [${from}]}} /${family}${arguments}) => x;
"#,
        node,
        family,
        arguments,
        from,
        to
    )
}

/// Russell's carrier, `Fam.{u, v | u + 1 ≤ v} : Type v | mk(A : Type u, f : (A) -> Fam.{u, v})`, carrying `variances`.
fn russell(variances: &[&str]) -> String {
    let carried = carried(variances);

    fill!(
        r#"
#{universe_context = {parameter_count = 2, constraints = [u + 1 <= v]}${carried}}
induct /Fam: pub #{level = v} Type
| mk(A: #{level = u} Type, f: (x: A) -> #{node = InductType, universes = {levels = [u, v]}} /Fam())
end
"#,
        carried
    )
}

fn refusals(text: &str) -> Vec<Refusal> {
    text_refusals(text)
}

/// Whether the identity put at two instances was itself refused: the walk's own verdict on the pair, apart from anything the reconciliation says of the declaration.
fn coercion_refused(verdicts: &[Refusal]) -> bool {
    verdicts.iter().any(|verdict| {
        verdict.name == Some(global("coerce")) && matches!(verdict.error, Error::Mismatch { .. })
    })
}

fn denied(verdicts: &[Refusal], family: Global, level: usize) -> bool {
    verdicts.iter().any(|verdict| {
        verdict.error
            == Error::VarianceDenied {
                name: family,
                level,
            }
    })
}

// The level types `Wrap`'s parameter and nothing it holds, so the two instances are one type.
#[test]
fn two_instances_apart_in_an_irrelevant_level_convert() {
    let module = wrap(&["Irrelevant"]) + &coercion("InductType", "Wrap", "(#NatType)", "0", "1");

    assert_eq!(refusals(&module), Vec::new());
}

// `Box` holds a `Type u`, carried honestly and carried with no vector at all.
#[test]
fn an_invariant_level_is_compared() {
    for variances in [&["Invariant"][..], &[]] {
        let module = holding(variances) + &coercion("InductType", "Box", "()", "1", "0");

        assert!(coercion_refused(&refusals(&module)));
    }
}

// The lie that would read `box(Type 0) : Box.{1}` back at `Box.{0}`: the walk compares two instances by the vector it computed, so the coercion is refused, and the entry carrying the lie is denied where it is declared, since the elaborator of a later unit reads what an entry carries. An entry past the declaration's count is denied the same way.
#[test]
fn a_carried_irrelevance_the_walk_denies_is_refused_and_read_by_no_comparison() {
    let family = global("Box");
    let believed =
        refusals(&(holding(&["Irrelevant"]) + &coercion("InductType", "Box", "()", "1", "0")));
    assert!(coercion_refused(&believed));
    assert!(denied(&believed, family, 0));

    let overlong = refusals(
        &(holding(&["Invariant", "Irrelevant"]) + &coercion("InductType", "Box", "()", "1", "1")),
    );
    assert!(denied(&overlong, family, 1));
}

// `Wrap` carried as invariant in a level its declaration never mentions, which is what a family read before its payload was known carries: the walk compares two instances by the vector it computed, in which the level is irrelevant, so the coercion between them stands, and a carried vector that claims less is denied nothing.
#[test]
fn a_carried_invariance_the_walk_would_grant_is_read_by_no_comparison() {
    let carried = |to: &str| {
        refusals(&(wrap(&["Invariant"]) + &coercion("InductType", "Wrap", "(#NatType)", "0", to)))
    };

    assert_eq!(carried("0"), Vec::new());
    assert_eq!(carried("1"), Vec::new());
}

// The certifier sets no level of a definition apart: `Families` is implemented in `curios-elab` alone and `convert`'s level comparison passes `&()`, so `held.{1}` read back at `held.{0}` is refused. What the elaborator concluded of a definition's vector is its own (`curios_elab::Vectors`), which Core holds nothing of, so a later unit's elaborator is wrong by it alone, and this is the second opinion that catches it.
#[test]
fn a_definitions_instances_are_compared_at_every_level() {
    let refused = refusals(
        r#"
#{universe_context = {parameter_count = 1}}
let /held: #{level = u + 1} Type =
    #{level = u} Type;

let /coerce: (x: #{universes = {levels = [1]}} /held) -> #{universes = {levels = [0]}} /held =
    (x: #{universes = {levels = [1]}} /held) => x;
"#,
    );

    assert!(
        coercion_refused(&refused),
        "the higher instance is no type at the lower instance's sort: {refused:?}",
    );
}

// `Box` holds its level only as the element of an intrinsic carrier: a list, a `#BoxType` or a description of `Type u`. A carrier is compared by its element, so two instances apart in the level hold carriers of different universes, and granted irrelevant, `box([Type 0]) : Box.{1}` read back at `Box.{0}` would list `Type 0` among the types of `Type 0`. Carried honestly the coercion is refused, and nothing else is; carried as irrelevant the declaration is denied.
#[test]
fn a_level_only_a_carriers_element_holds_is_invariant() {
    let family = global("Box");
    for former in ["#ListType", "#BoxType", "#IoType"] {
        let payload = fill!("${former}(#{level = u} Type)", former);
        let coerced = coercion("InductType", "Box", "()", "1", "0");

        let honest = refusals(&(boxed(&["Invariant"], &payload) + &coerced));
        assert!(only_the_coercion_refused(&honest), "{honest:?}");

        let lying = refusals(&(boxed(&["Irrelevant"], &payload) + &coerced));
        assert!(denied(&lying, family, 0), "{lying:?}");
    }
}

// `Fam`'s first level reaches no payload and no index type, and its constructor's target puts it at `Box`'s invariant position: two instances apart in it have different inhabitants at one index. Carried honestly the coercion is refused; carried as irrelevant the declaration is.
#[test]
fn a_level_only_an_index_target_mentions_is_invariant() {
    let module = |variances: &[&str]| {
        let carried = carried(variances);
        holding(&["Invariant"])
            + &fill!(
                r#"
#{universe_context = {parameter_count = 2, constraints = [u + 1 <= v]}${carried}}
induct /Fam: (D: #{level = v} Type) -> pub Type
| mk(): (#{node = InductType, universes = {levels = [u]}} /Box())
end
"#,
                carried
            )
            + &coercion(
                "InductType",
                "Fam",
                "()(#{node = InductType, universes = {levels = [0]}} /Box())",
                "0, 2",
                "1, 2",
            )
    };

    assert!(coercion_refused(&refusals(&module(&[
        "Invariant",
        "Invariant"
    ]))));
    assert!(denied(
        &refusals(&module(&["Irrelevant", "Invariant"])),
        global("Fam"),
        0
    ));
}

// A concept-shaped struct: the level its method binds at is held by a field, and the level of its carrier's codomain by the parameter's type alone.
#[test]
fn a_concepts_method_level_is_compared() {
    let module = |variances: &[&str], from: &str, to: &str, carrier: &str| {
        let carried = carried(variances);
        fill!(
            r#"
#{universe_context = {parameter_count = 2}${carried}}
struct /Carrier(M: (T: #{level = u} Type) -> #{level = v} Type): pub #{level = max(u + 1, v)} Type {
    pure: (A: #{level = u} Type, x: A) -> M(A),
}

let /coerce: (
    x: #{node = StructType, universes = {levels = [${from}]}} /Carrier((T: Type) => #NatType)) ->
    #{node = StructType, universes = {levels = [${to}]}}
    /Carrier(${carrier}) =
    (x: #{node = StructType, universes = {levels = [${from}]}} /Carrier((T: Type) => #NatType)) => x;
"#,
            carried,
            from,
            to,
            carrier
        )
    };
    let honest = ["Invariant", "Irrelevant"];
    let (low, high) = (
        "(T: Type) => #NatType",
        "(T2: #{level = 1} Type) => #NatType",
    );

    assert_eq!(refusals(&module(&honest, "0, 0", "0, 1", low)), Vec::new());
    assert!(coercion_refused(&refusals(&module(
        &honest, "0, 1", "1, 1", high
    ))));
    assert!(denied(
        &refusals(&module(&["Irrelevant", "Irrelevant"], "0, 1", "1, 1", high)),
        global("Carrier"),
        0
    ));
}

// `Held` reaches a family a unit in scope declares, which answers from the vector the certifier filed for it, its unit's record's. So an irrelevance `Held` carries is granted over a scope's irrelevant `Wrap` and denied over its invariant `Box`, and over a `Box` whose entry carries a lie beside the record its honest walk filed it is denied as well, what an entry carries being read by no judgment.
#[test]
fn a_family_of_a_unit_in_scope_answers_from_what_the_certifier_filed() {
    let held = |result_sort: &str, payload: &str| {
        fill!(
            r#"
#{universe_context = {parameter_count = 1}, variances = [Irrelevant]}
induct /Held: pub ${result_sort}
| c(x: ${payload})
end
"#,
            result_sort,
            payload
        )
    };
    let judged = |text: &str, scope: &AlreadyJudged| {
        fixture_refusals(&core_text_module(text), BUDGET, &scope.globals())
    };
    let walked_scope = |scope: &str| already_judged(&core_text_module(scope));
    let over_wrap = held(
        "#{level = u} Type",
        "#{node = InductType, universes = {levels = [u]}} /Wrap(#NatType)",
    );
    let over_box = held(
        "#{level = u + 1} Type",
        "#{node = InductType, universes = {levels = [u]}} /Box()",
    );

    assert_eq!(
        judged(&over_wrap, &walked_scope(&wrap(&["Irrelevant"]))),
        Vec::new()
    );
    assert!(denied(
        &judged(&over_box, &walked_scope(&holding(&["Invariant"]))),
        global("Held"),
        0
    ));
    let honest = walked(&core_text_module(&holding(&["Invariant"])))
        .certification()
        .clone();
    let lying = AlreadyJudged::with(&core_text_module(&holding(&["Irrelevant"])), &honest);
    assert!(denied(&judged(&over_box, &lying), global("Held"), 0));
}

// `Uses` mentions its level only on `Alias.{u}(A)`, which unfolds to `A`: the recomputation reads the reduct and grants the irrelevance the entry carries.
#[test]
fn a_level_a_reduction_removes_is_carried_as_irrelevant() {
    let module = r#"
#{universe_context = {parameter_count = 1}}
let /Alias: (A: #{level = u} Type) -> #{level = u} Type =
    (A: #{level = u} Type) => A;

#{universe_context = {parameter_count = 1}, variances = [Irrelevant]}
induct /Uses(A: #{level = u} Type): pub #{level = u} Type
| c(x: (#{universes = {levels = [u]}} /Alias)(A))
end
"#
    .to_string()
        + &coercion("InductType", "Uses", "(#NatType)", "0", "1");

    assert_eq!(refusals(&module), Vec::new());
}

/// Whether every refusal is the coercion's: the declarations the fixture forges were accepted, so a refused coercion is the walk's verdict on the instances and not the echo of a family it refused.
fn only_the_coercion_refused(verdicts: &[Refusal]) -> bool {
    coercion_refused(verdicts)
        && verdicts
            .iter()
            .all(|verdict| verdict.name == Some(global("coerce")))
}

// `Arm`'s first level is stated by one arm of a match stuck on its parameter and by no other part the walk reads: a stuck form is read through its children, so the arm's `Type u` holds the level, and two instances apart in it are two types. Granted irrelevant, `c(Type 0): Arm.{1, 2}(true)` read at `Arm.{0, 2}(true)` would hold `Type 0` at `Type 0`. Carried honestly the coercion is refused, and nothing else is; carried as irrelevant the declaration is denied.
#[test]
fn a_level_one_arm_of_a_stuck_match_states_is_invariant() {
    let module = |variances: &[&str]| {
        let carried = carried(variances);
        fill!(
            r#"
#{universe_context = {parameter_count = 2, constraints = [u + 1 <= v]}${carried}}
induct /Arm(b: #BoolType): pub #{level = v} Type
| c(T: #{goal = #{level = v} Type} match b | false => #NatType | true => #{level = u} Type end)
end
"#,
            carried
        ) + &coercion("InductType", "Arm", "(true)", "0, 2", "1, 2")
    };

    assert!(only_the_coercion_refused(&refusals(&module(&[
        "Invariant",
        "Invariant"
    ]))));
    assert!(denied(
        &refusals(&module(&["Irrelevant", "Invariant"])),
        global("Arm"),
        0
    ));
}

// A record's walks read it under its own constraints, whatever was declared before it: `Held`'s field is a match on a proof of `Pinned.{u, v}`, an instance only `u + 1 <= v` allows, so under it the match is its arm and `u`, which its goal alone states, is irrelevant. Read under the constraints of `between`, which has none, the match stands and the honest vector is denied. With nothing between, the declaration before states the same constraint and hides it. It fails where stating a record leaves the constraints of another item assumed.
#[test]
fn a_records_levels_are_read_under_its_own_constraints() {
    for between in ["", "let /between: #NatType =\n    0;\n"] {
        let module = fill!(
            r#"
#{universe_context = {parameter_count = 2, constraints = [u + 1 <= v]}}
induct /Pinned: (n: #NatType) -> pub Prop
| pin(n: #NatType): (n)
end

${between}
#{universe_context = {parameter_count = 2, constraints = [u + 1 <= v]}, variances = [Irrelevant, Irrelevant]}
struct /Held(h: #{node = InductType, universes = {levels = [u, v]}} /Pinned()(0)): pub #{level = u} Type {
    x:
        #{goal = #{level = u} Type, cases = {family = /Pinned, stated = #{node = InductType, universes = {levels = [u, v]}} /Pinned()(0)}}
        match h | pin(n) => #NatType end,
}
"#,
            between
        );

        assert_eq!(refusals(&module), Vec::new(), "after `{between}`");
    }
}

// `Hidden` states its level in one place, the argument of a match stuck on its parameter: each arm hands the argument back and names no level of the family, so only the walk's reading of what a stuck head is applied to holds it. Granted irrelevant, `Hidden.{1}` read at `Hidden.{0}` would hand `Q` one universe as another. Carried honestly the coercion is refused, and nothing else is; carried as irrelevant the declaration is denied. It fails where a stuck application is read through its head alone. The walk is one function for both checkers, and no surface program states a level, so it is put here alone.
#[test]
fn a_level_only_a_stuck_matchs_argument_states_is_invariant() {
    let module = |variances: &[&str]| {
        let carried = carried(variances);
        fill!(
            r#"
#{universe_context = {parameter_count = 1, constraints = [u + 1 <= 2]}${carried}}
induct /Hidden(b: #BoolType, Q: (X: #{level = 2} Type) -> Type): pub #{level = 3} Type
| hide(
    q: Q((#{goal = (X: #{level = 2} Type) -> #{level = 2} Type}
        match b
        | false => (X: #{level = 2} Type) => X
        | true => (X: #{level = 2} Type) => X
        end)(#{level = u} Type))
)
end
"#,
            carried
        ) + &coercion(
            "InductType",
            "Hidden",
            "(true, (X: #{level = 2} Type) => #NatType)",
            "1",
            "0",
        )
    };

    let honest = refusals(&module(&["Invariant"]));
    assert!(only_the_coercion_refused(&honest), "{honest:?}");
    let lying = refusals(&module(&["Irrelevant"]));
    assert!(denied(&lying, global("Hidden"), 0), "{lying:?}");
}

// `Held` reaches `Box` only through `Pick`, a definition whose value is `Box.{l}` and names its second level nowhere: the walk reads the payload's reduct, so the first level stands at `Box`'s invariant position and the unfolding drops the second. Two instances apart in the first are refused at the coercion and nowhere else, two apart in the second convert, and carried as irrelevant in the first the declaration is denied.
#[test]
fn a_level_reached_through_a_definition_the_walk_unfolds_is_invariant() {
    let module = |variances: &[&str], from: &str, to: &str| {
        let carried = carried(variances);
        holding(&["Invariant"])
            + &fill!(
                r#"
#{universe_context = {parameter_count = 2}}
let /Pick: #{level = u + 1} Type =
    #{node = InductType, universes = {levels = [u]}} /Box();

#{universe_context = {parameter_count = 2}${carried}}
induct /Held: pub #{level = u + 1} Type
| c(x: #{universes = {levels = [u, v]}} /Pick)
end
"#,
                carried
            )
            + &coercion("InductType", "Held", "()", from, to)
    };
    let honest = ["Invariant", "Irrelevant"];

    assert!(only_the_coercion_refused(&refusals(&module(
        &honest, "0, 0", "1, 0"
    ))));
    assert_eq!(refusals(&module(&honest, "0, 0", "0, 1")), Vec::new());
    assert!(denied(
        &refusals(&module(&["Irrelevant", "Irrelevant"], "0, 0", "1, 0")),
        global("Held"),
        0
    ));
}

/// Whether `name` was refused for a conversion that did not hold.
fn mismatched(verdicts: &[Refusal], name: Global) -> bool {
    verdicts.iter().any(|verdict| {
        verdict.name == Some(name) && matches!(verdict.error, Error::Mismatch { .. })
    })
}

// Russell's carrier, `Fam.{i, o | i + 1 ≤ o} : Type o | mk(A : Type i, f : (A) -> Fam.{i, o})`, reaches its second level in its result sort and at its own position in the forward field's codomain, and the fixpoint grants that level irrelevant: the two instances' telescopes convert entry by entry, so `Fam.{0, 1}` and `Fam.{0, 2}` are one type and the identity across them stands. Carried as irrelevant in the payload's level as well the declaration is denied, which is the level the payload's `Type` holds.
#[test]
fn the_level_a_carrier_stands_at_is_irrelevant_where_its_payloads_level_is_not() {
    let honest = ["Invariant", "Irrelevant"];

    assert_eq!(
        refusals(&(russell(&honest) + &coercion("InductType", "Fam", "()", "0, 1", "0, 2"))),
        Vec::new()
    );
    assert_eq!(
        refusals(&(russell(&honest) + &coercion("InductType", "Fam", "()", "0, 2", "0, 1"))),
        Vec::new()
    );
    let lying = refusals(
        &(russell(&["Irrelevant", "Irrelevant"])
            + &coercion("InductType", "Fam", "()", "0, 1", "0, 2")),
    );
    assert!(denied(&lying, global("Fam"), 0));
}

// Russell's self-application over that carrier: `Fam.{0, 1}/mk(Fam.{0, 1}, (x) => x)` hands the family's own type, a `Type 1`, to the payload the declaration stands at `Type 0`. The irrelevance makes `Fam.{0, 1}` one type with `Fam.{0, o}` for every `o`, so the paradox needs no instance spelled at the payload's sort; what refuses it is the sort the declaration states at the instance written, which conversion comparing nothing at the level does not move, and the declaration itself stands.
#[test]
fn russells_self_application_is_refused_at_the_sort_its_instance_states() {
    let verdicts = refusals(
        &(russell(&["Invariant", "Irrelevant"])
            + r#"
let /russell: #{node = InductType, universes = {levels = [0, 1]}} /Fam() =
    #{node = Variant, universes = {levels = [0, 1]}}
    /Fam/mk(
        #{node = InductType, universes = {levels = [0, 1]}} /Fam(),
        (x: #{node = InductType, universes = {levels = [0, 1]}} /Fam()) => x);
"#),
    );

    assert!(mismatched(&verdicts, global("russell")), "{verdicts:?}");
    assert!(!denied(&verdicts, global("Fam"), 1), "{verdicts:?}");
}

// The two instances convert, and their sorts do not: `Fam.{0, 2}` is no inhabitant of `Type 1`, though `Fam.{0, 1}` is and the two are one type. A level conversion reads at nothing is still read where the declaration states the sort, so the irrelevance transports terms between the two types and never the types between the two sorts.
#[test]
fn an_irrelevant_levels_higher_instance_is_no_type_at_the_lower_instances_sort() {
    let verdicts = refusals(
        &(russell(&["Invariant", "Irrelevant"])
            + r#"
let /lowered: #{level = 1} Type =
    #{node = InductType, universes = {levels = [0, 2]}} /Fam();
"#),
    );

    assert!(mismatched(&verdicts, global("lowered")), "{verdicts:?}");
}

/// `Held@{u}(n)`'s payload is a group's member applied to the family's parameter, a recursion stuck on `n` whose base case is `Type u`, so the level reaches the payload only through a group no reduction opens; `Lied` is the same family carrying that level as irrelevant; `Dropped@{u}(n)`'s group states `u` in its member's type and its body is `#NatType`. `lowered` claims a `Held` at level 1 one at level 0, and `moved` a `Dropped`.
const LEVELS_A_GROUP_HOLDS: &str = r#"
#{rec = /m, universe_context = {parameter_count = 1}}
let /m: (k: #NatType) -> #{level = u + 1} Type =
    (k: #NatType) =>
        #{goal = #{level = u + 1} Type}
        match k
        | 0 =>
            #{level = u}
            Type
        | j + 1 =>
            (#{universes = {levels = [u]}} /m)(j)
        end;
#{universe_context = {parameter_count = 1}}
induct /Held(n: #NatType): pub #{level = u + 2} Type
| held(
    x: (#{universes = {levels = [u]}} /m)(n))
end
#{rec = /lied_m, universe_context = {parameter_count = 1}}
let /lied_m: (k: #NatType) -> #{level = u + 1} Type =
    (k: #NatType) =>
        #{goal = #{level = u + 1} Type}
        match k
        | 0 =>
            #{level = u}
            Type
        | j + 1 =>
            (#{universes = {levels = [u]}} /lied_m)(j)
        end;
#{universe_context = {parameter_count = 1}, variances = [Irrelevant]}
induct /Lied(n: #NatType): pub #{level = u + 2} Type
| lied(
    x: (#{universes = {levels = [u]}} /lied_m)(n))
end
#{rec = /dropped_m, universe_context = {parameter_count = 1}}
let /dropped_m: (k: #NatType) -> #{level = u + 1} Type =
    (k: #NatType) =>
        #NatType;
#{universe_context = {parameter_count = 1}}
induct /Dropped(n: #NatType): pub #{level = u + 2} Type
| dropped(
    x: (#{universes = {levels = [u]}} /dropped_m)(n))
end
let /lowered : (n: #NatType, h: #{node = InductType, universes = {levels = [1]}} /Held(n)) -> #{node = InductType, universes = {levels = [0]}} /Held(n) =
    (n: #NatType, h: #{node = InductType, universes = {levels = [1]}} /Held(n)) =>
        h;
let /moved : (n: #NatType, h: #{node = InductType, universes = {levels = [1]}} /Dropped(n)) -> #{node = InductType, universes = {levels = [0]}} /Dropped(n) =
    (n: #NatType, h: #{node = InductType, universes = {levels = [1]}} /Dropped(n)) =>
        h;
/std/Bool/False
"#;

// A level a group in a payload holds is compared, and one a reduction of the group removes is not: granted irrelevant, `held(0, Type 0) : Held@{1}(0)` read at `Held@{0}(0)` would hold `Type 0` at `Type 0`. So `lowered` is refused, `Lied` is denied the irrelevance it carries, and `moved` stands.
#[test]
fn a_level_a_group_in_a_payload_holds_is_invariant() {
    let verdicts = core_text_refusals(&fill!(
        "${PROPOSITIONS}\n${LEVELS_A_GROUP_HOLDS}",
        PROPOSITIONS,
        LEVELS_A_GROUP_HOLDS
    ));

    assert!(mismatched(&verdicts, global("lowered")), "{verdicts:?}");
    assert!(denied(&verdicts, global("Lied"), 0), "{verdicts:?}");
    for symbol in ["Held", "Dropped", "moved"] {
        assert!(
            verdicts
                .iter()
                .all(|verdict| verdict.name != Some(global(symbol))),
            "{symbol}: {verdicts:?}"
        );
    }
}

/// `Held.{u}(n : Nat) : ${sort}`, carrying `variances`, holds a match stuck on `n` whose successor arm is `arm`, beside `/m`, a recursion that states `u` only in a parameter's type; and the identity from `Held.{0}(3)` to `Held.{1}(3)`.
fn stuck_tail(variances: &[&str], sort: &str, arm: &str) -> String {
    let carried = carried(variances);
    fill!(
        r#"
#{rec = /m, universe_context = {parameter_count = 1}}
let /m: (B: #{level = u} Type, k: #NatType) -> Type =
    (B: #{level = u} Type, k: #NatType) =>
        #{goal = Type}
        match k
        | 0 =>
            #NatType
        | j + 1 =>
            (#{universes = {levels = [u]}} /m)(B, j)
        end;
#{universe_context = {parameter_count = 1}${carried}}
induct /Held(n: #NatType): pub ${sort}
| held(
    x: #{goal = ${sort}}
        match n
        | 0 =>
            #NatType
        | j + 1 =>
            ${arm}
        end)
end
"#,
        carried,
        sort,
        arm,
    ) + &coercion("InductType", "Held", "(3)", "0", "1")
}

// A level only a member's parameter states, which no unfolding holds, is irrelevant where the arm of a stuck match calls the member, and the two instances are one type; one the arm itself holds is invariant.
#[test]
fn a_level_a_block_whose_tail_is_stuck_does_not_hold_is_irrelevant() {
    let unheld = stuck_tail(
        &["Irrelevant"],
        "Type",
        "{#NatType, (#{universes = {levels = [u]}} /m)(#NatType, j)}",
    );
    assert_eq!(refusals(&unheld), Vec::new());

    let held = |variances: &[&str]| {
        refusals(&stuck_tail(
            variances,
            "#{level = u + 1} Type",
            "#{level = u} Type",
        ))
    };
    assert!(only_the_coercion_refused(&held(&["Invariant"])));
    assert!(denied(&held(&["Irrelevant"]), global("Held"), 0));
}

/// `f.{u, v}(A : Type v, n : Nat) : Type (u + 1)` is a group's member applied, a recursion stuck on `n` whose zero arm answers `Type u` and which states `v` only in its parameter's type, which no unfolding holds; `same` checks a value of one instance at another apart in `v` alone, and `held` at one apart in `u`, at two ground levels.
const A_GROUP_AT_TWO_INSTANCES: &str = r#"
#{rec = /m, universe_context = {parameter_count = 2}}
let /m: (B: #{level = v} Type, k: #NatType) -> #{level = u + 1} Type =
    (B: #{level = v} Type, k: #NatType) =>
        #{goal = #{level = u + 1} Type}
        match k
        | 0 =>
            #{level = u}
            Type
        | j + 1 =>
            (#{universes = {levels = [u, v]}} /m)(B, j)
        end;
#{universe_context = {parameter_count = 2}}
let /f : (A: #{level = v} Type, n: #NatType) -> #{level = u + 1} Type =
    (A: #{level = v} Type, n: #NatType) =>
        (#{universes = {levels = [u, v]}} /m)(A, n);
let /same : (n: #NatType, x: (#{universes = {levels = [0, 0]}} /f)(#NatType, n)) -> (#{universes = {levels = [0, 1]}} /f)(#NatType, n) =
    (n: #NatType, x: (#{universes = {levels = [0, 0]}} /f)(#NatType, n)) =>
        x;
let /held : (n: #NatType, x: (#{universes = {levels = [0, 0]}} /f)(#NatType, n)) -> (#{universes = {levels = [1, 0]}} /f)(#NatType, n) =
    (n: #NatType, x: (#{universes = {levels = [0, 0]}} /f)(#NatType, n)) =>
        x;
/std/Bool/True/qed()
"#;

// Two instances of one group apart only at a position no unfolding holds unfold to terms apart only there, again and again, so they are one: `same` stands, its two calls stuck on `n` and apart in `v` alone. Apart where the zero arm answers a `Type`, two unequal ground levels are two terms, and `held` is refused.
#[test]
fn a_group_compares_at_the_levels_its_unfolding_holds() {
    let verdicts = core_text_refusals(&fill!(
        "${PROPOSITIONS}\n${A_GROUP_AT_TWO_INSTANCES}",
        PROPOSITIONS,
        A_GROUP_AT_TWO_INSTANCES
    ));

    assert!(mismatched(&verdicts, global("held")), "{verdicts:?}");
    for symbol in ["f", "same"] {
        assert!(
            verdicts
                .iter()
                .all(|verdict| verdict.name != Some(global(symbol))),
            "{symbol}: {verdicts:?}"
        );
    }
}

/// `Kd.{u, v | u + 1 ≤ v}(p : TEq.{v}(Type u, Type u)) : Type v | c(T : match p | trefl(@C) => C)`, its match stating the instance it eliminates, carrying `variances`, and the identity from `Kd.{1, 2}` at `trefl(@Type 1)` to `Kd.{0, 2}` at `trefl(@Type 0)`.
fn stated_instance(variances: &[&str]) -> String {
    let carried = carried(variances);
    fill!(
        r#"
#{universe_context = {parameter_count = 1}}
induct /TEq: (a: #{level = u} Type, b: #{level = u} Type) -> pub #{level = u + 1} Prop
| trefl(@c: #{level = u} Type): (c, c)
end

#{universe_context = {parameter_count = 2, constraints = [u + 1 <= v]}${carried}}
induct /Kd(
    p: #{node = InductType, universes = {levels = [v]}} /TEq()(#{level = u} Type, #{level = u} Type)
): pub #{level = v} Type
| c(
    T:
        #{
            goal = #{level = v} Type,
            cases = {family = /TEq, 
                stated =
                    #{node = InductType, universes = {levels = [v]}}
                    /TEq()(#{level = u} Type, #{level = u} Type)}}
        match p
        | trefl(@C) => C
        end
)
end

let /coerce: (x: #{node = InductType, universes = {levels = [1, 2]}} /Kd((#{universes = {levels = [2]}} /TEq/trefl)(@#{level = 1} Type))) ->
    #{node = InductType, universes = {levels = [0, 2]}}
    /Kd((#{universes = {levels = [2]}} /TEq/trefl)(@#{level = 0} Type)) =
    (x: #{node = InductType, universes = {levels = [1, 2]}} /Kd((#{universes = {levels = [2]}} /TEq/trefl)(@#{level = 1} Type))) => x;
"#,
        carried
    )
}

// `Kd`'s first level is stated by the instance its match on its proof parameter states, which definitional K reads the arm's binder off, and by no other part the walk reads: the head is a variable, the arm a fresh binder, the goal `Type v`, and the parameter's type no instance holds. So the stated instance holds the level, and two instances apart in it are two types: granted irrelevant, `c(Type 0): Kd.{1, 2}(trefl(@Type 1))` read at `Kd.{0, 2}(trefl(@Type 0))` would hold `Type 0` at `Type 0`, the two proofs one by irrelevance. Carried honestly the coercion is refused, and nothing else is; carried as irrelevant the declaration is denied.
#[test]
fn a_level_only_the_instance_a_match_states_holds_is_invariant() {
    assert!(only_the_coercion_refused(&refusals(&stated_instance(&[
        "Invariant",
        "Invariant"
    ]))));
    assert!(denied(
        &refusals(&stated_instance(&["Irrelevant", "Invariant"])),
        global("Kd"),
        0
    ));
}

/// Two instances of one group apart in `v`, which each group's unfolding holds by a route of its own: its sibling's zero arm (`by_sibling`), the argument of its own recursive call (`by_argument`), another group called in an arm (`by_nested`), a family at a level it is invariant in (`by_family`), a constructor's value at that level under a family irrelevant in its own (`by_value`), and a definition the walk unfolds (`by_definition`). Each `coerce_*` reads `v = 0` at `v = 1`.
const LEVELS_A_GROUP_REACHES: &str = r#"
#{universe_context = {parameter_count = 1}}
induct /Box: pub #{level = u + 1} Type
| box(T: #{level = u} Type)
end

#{universe_context = {parameter_count = 1}}
induct /Is(b: #{node = InductType, universes = {levels = [u]}} /Box()): pub #{level = u + 1} Type
| yes()
end

#{universe_context = {parameter_count = 1}}
let /Pick: #{level = u + 1} Type =
    #{level = u} Type;

#{rec = /sibling_a, universe_context = {parameter_count = 2, constraints = [v + 2 <= u]}}
let /sibling_a: (k: #NatType) -> #{level = u} Type =
    (k2: #NatType) =>
        #{goal = #{level = u} Type}
        match k2 | 0 => #NatType | s + 1 => (#{universes = {levels = [u, v]}} /sibling_b)(s) end;
#{rec = /sibling_a, universe_context = {parameter_count = 2, constraints = [v + 2 <= u]}}
let /sibling_b: (k3: #NatType) -> #{level = u} Type =
    (k4: #NatType) =>
        #{goal = #{level = u} Type}
        match k4 | 0 => #{level = v} Type | s2 + 1 => (#{universes = {levels = [u, v]}} /sibling_a)(s2) end;
#{universe_context = {parameter_count = 2, constraints = [v + 2 <= u]}}
let /by_sibling: (n: #NatType) -> #{level = u} Type =
    (n: #NatType) =>
        (#{universes = {levels = [u, v]}} /sibling_a)(n);

#{rec = /by_argument_from, universe_context = {parameter_count = 2, constraints = [v + 2 <= u]}}
let /by_argument_from: (T: #{level = v + 1} Type, k: #NatType) -> #{level = u} Type =
    (T: #{level = v + 1} Type, k: #NatType) =>
        #{goal = #{level = u} Type}
        match k
        | 0 => T
        | j + 1 => (#{universes = {levels = [u, v]}} /by_argument_from)(#{level = v} Type, j)
        end;
#{universe_context = {parameter_count = 2, constraints = [v + 2 <= u]}}
let /by_argument: (n: #NatType) -> #{level = u} Type =
    (n: #NatType) =>
        (#{universes = {levels = [u, v]}} /by_argument_from)(#NatType, n);

#{rec = /by_nested_inner, universe_context = {parameter_count = 2, constraints = [v + 2 <= u]}}
let /by_nested_inner: (l: #NatType) -> #{level = u} Type =
    (l: #NatType) =>
        #{goal = #{level = u} Type}
        match l
        | 0 => #{level = v} Type
        | h + 1 => (#{universes = {levels = [u, v]}} /by_nested_inner)(h)
        end;
#{rec = /by_nested_from, universe_context = {parameter_count = 2, constraints = [v + 2 <= u]}}
let /by_nested_from: (k: #NatType) -> #{level = u} Type =
    (k: #NatType) =>
        #{goal = #{level = u} Type}
        match k
        | 0 => #NatType
        | j + 1 =>
            (#{universes = {levels = [u, v]}} /by_nested_inner)(j)
        end;
#{universe_context = {parameter_count = 2, constraints = [v + 2 <= u]}}
let /by_nested: (n: #NatType) -> #{level = u} Type =
    (n: #NatType) =>
        (#{universes = {levels = [u, v]}} /by_nested_from)(n);

#{rec = /by_family_from, universe_context = {parameter_count = 2, constraints = [v + 2 <= u]}}
let /by_family_from: (k: #NatType) -> #{level = u} Type =
    (k: #NatType) =>
        #{goal = #{level = u} Type}
        match k
        | 0 => #{node = InductType, universes = {levels = [v]}} /Box()
        | j + 1 => (#{universes = {levels = [u, v]}} /by_family_from)(j)
        end;
#{universe_context = {parameter_count = 2, constraints = [v + 2 <= u]}}
let /by_family: (n: #NatType) -> #{level = u} Type =
    (n: #NatType) =>
        (#{universes = {levels = [u, v]}} /by_family_from)(n);

#{rec = /by_value_from, universe_context = {parameter_count = 2, constraints = [v + 2 <= u]}}
let /by_value_from: (k: #NatType) -> #{level = u} Type =
    (k: #NatType) =>
        #{goal = #{level = u} Type}
        match k
        | 0 => #{node = InductType, universes = {levels = [v]}} /Is(#{node = Variant, universes = {levels = [v]}} /Box/box(#NatType))
        | j + 1 => (#{universes = {levels = [u, v]}} /by_value_from)(j)
        end;
#{universe_context = {parameter_count = 2, constraints = [v + 2 <= u]}}
let /by_value: (n: #NatType) -> #{level = u} Type =
    (n: #NatType) =>
        (#{universes = {levels = [u, v]}} /by_value_from)(n);

#{rec = /by_definition_from, universe_context = {parameter_count = 2, constraints = [v + 2 <= u]}}
let /by_definition_from: (k: #NatType) -> #{level = u} Type =
    (k: #NatType) =>
        #{goal = #{level = u} Type}
        match k
        | 0 => #{universes = {levels = [v]}} /Pick
        | j + 1 => (#{universes = {levels = [u, v]}} /by_definition_from)(j)
        end;
#{universe_context = {parameter_count = 2, constraints = [v + 2 <= u]}}
let /by_definition: (n: #NatType) -> #{level = u} Type =
    (n: #NatType) =>
        (#{universes = {levels = [u, v]}} /by_definition_from)(n);

let /coerce_sibling : (n: #NatType, x: (#{universes = {levels = [3, 0]}} /by_sibling)(n)) -> (#{universes = {levels = [3, 1]}} /by_sibling)(n) =
    (n: #NatType, x: (#{universes = {levels = [3, 0]}} /by_sibling)(n)) => x;
let /coerce_argument : (n: #NatType, x: (#{universes = {levels = [3, 0]}} /by_argument)(n)) -> (#{universes = {levels = [3, 1]}} /by_argument)(n) =
    (n: #NatType, x: (#{universes = {levels = [3, 0]}} /by_argument)(n)) => x;
let /coerce_nested : (n: #NatType, x: (#{universes = {levels = [3, 0]}} /by_nested)(n)) -> (#{universes = {levels = [3, 1]}} /by_nested)(n) =
    (n: #NatType, x: (#{universes = {levels = [3, 0]}} /by_nested)(n)) => x;
let /coerce_family : (n: #NatType, x: (#{universes = {levels = [3, 0]}} /by_family)(n)) -> (#{universes = {levels = [3, 1]}} /by_family)(n) =
    (n: #NatType, x: (#{universes = {levels = [3, 0]}} /by_family)(n)) => x;
let /coerce_value : (n: #NatType, x: (#{universes = {levels = [3, 0]}} /by_value)(n)) -> (#{universes = {levels = [3, 1]}} /by_value)(n) =
    (n: #NatType, x: (#{universes = {levels = [3, 0]}} /by_value)(n)) => x;
let /coerce_definition : (n: #NatType, x: (#{universes = {levels = [3, 0]}} /by_definition)(n)) -> (#{universes = {levels = [3, 1]}} /by_definition)(n) =
    (n: #NatType, x: (#{universes = {levels = [3, 0]}} /by_definition)(n)) => x;
/std/Bool/True/qed()
"#;

// A level a group's unfolding reaches by any route tells two of its instances apart: through a sibling the member calls, an argument it calls itself at, another group called in an arm, a family or a constructor's value at a level the family is invariant in, and a definition the walk unfolds. Each coercion is refused, and nothing it reads is.
#[test]
fn a_level_a_groups_unfolding_reaches_by_any_route_tells_two_instances_apart() {
    let verdicts = core_text_refusals(&fill!(
        "${PROPOSITIONS}\n${LEVELS_A_GROUP_REACHES}",
        PROPOSITIONS,
        LEVELS_A_GROUP_REACHES
    ));

    for route in [
        "sibling",
        "argument",
        "nested",
        "family",
        "value",
        "definition",
    ] {
        let coercion = format!("coerce_{route}");
        assert!(
            mismatched(&verdicts, global(&coercion)),
            "{route}: {verdicts:?}"
        );
        let declared = format!("by_{route}");
        assert!(
            verdicts
                .iter()
                .all(|verdict| verdict.name != Some(global(&declared))),
            "{declared}: {verdicts:?}"
        );
    }
    for symbol in ["Box", "Is", "Pick"] {
        assert!(
            verdicts
                .iter()
                .all(|verdict| verdict.name != Some(global(symbol))),
            "{symbol}: {verdicts:?}"
        );
    }
}

/// `Fam.{u, v}`'s first level reaches nothing but its constructor's index target, and there only through a group's member applied to the payload, a recursion stuck on `k` whose zero arm answers `Box.{u}`. `coerce` reads `Fam.{0, 3}` at `Fam.{1, 3}` at one index.
const AN_INDEX_TARGET_THROUGH_A_GROUP: &str = r#"
#{universe_context = {parameter_count = 1}}
induct /Box: pub #{level = u + 1} Type
| box(T: #{level = u} Type)
end

#{rec = /m, universe_context = {parameter_count = 2, constraints = [u + 2 <= v]}}
let /m: (j: #NatType) -> #{level = v} Type = (j: #NatType) => #{goal = #{level = v} Type} match j | 0 => #{node = InductType, universes = {levels = [u]}} /Box() | i + 1 => (#{universes = {levels = [u, v]}} /m)(i) end;

#{universe_context = {parameter_count = 2, constraints = [u + 2 <= v]}}
induct /Fam: (D: #{level = v} Type) -> pub Type
| mk(k: #NatType): ((#{universes = {levels = [u, v]}} /m)(k))
end

let /coerce: (k: #NatType, x: #{node = InductType, universes = {levels = [0, 3]}} /Fam()((#{universes = {levels = [0, 3]}} /m)(k))) -> #{node = InductType, universes = {levels = [1, 3]}} /Fam()((#{universes = {levels = [0, 3]}} /m)(k)) =
    (k: #NatType, x: #{node = InductType, universes = {levels = [0, 3]}} /Fam()((#{universes = {levels = [0, 3]}} /m)(k))) => x;
"#;

// A level an index target reaches through a group is held: the target's group answers `Box.{u}` where it bottoms out, so `Fam` is invariant in `u`, files that, and the coercion across two instances apart in it is refused, `Fam` itself standing.
#[test]
fn a_level_an_index_target_reaches_through_a_group_is_held() {
    let verdicts = refusals(AN_INDEX_TARGET_THROUGH_A_GROUP);

    assert!(only_the_coercion_refused(&verdicts), "{verdicts:?}");
}

/// A group that does not terminate, written in a binder's type at two instances apart in a level only its member's parameter type states: `same` reads one at the other.
const A_PARTIAL_GROUP_AT_TWO_INSTANCES: &str = r#"
induct /Is(k: #NatType): pub Type
| yes()
end

#{rec = /m, universe_context = {parameter_count = 1}}
let /m: (B: #{level = u} Type, k: #NatType) -> #NatType = (B: #{level = u} Type, k: #NatType) => (#{universes = {levels = [u]}} /m)(B, k);

let /same : (n: #NatType, p: #{node = InductType} /Is((#{universes = {levels = [0]}} /m)(#NatType, n))) -> #{node = InductType} /Is((#{universes = {levels = [1]}} /m)(#NatType, n)) =
    (n: #NatType, p: #{node = InductType} /Is((#{universes = {levels = [0]}} /m)(#NatType, n))) => p;
/std/Bool/True/qed()
"#;

// A group that may not terminate holds every position, its unfolding being one neither checker makes: the two instances are compared as they stand, and the level apart in them refuses `same` a mismatch, with nothing unfolded on the way.
#[test]
fn two_instances_of_a_group_that_may_not_terminate_are_refused_in_a_type() {
    let verdicts = core_text_refusals(&fill!(
        "${PROPOSITIONS}\n${A_PARTIAL_GROUP_AT_TWO_INSTANCES}",
        PROPOSITIONS,
        A_PARTIAL_GROUP_AT_TWO_INSTANCES
    ));

    assert!(
        refuses(&verdicts, Some("same"), |error| matches!(
            error,
            Error::Mismatch { .. }
        )),
        "{verdicts:?}"
    );
}

/// `g.{u}(b)` answers a `Wrap` of `Nat` or of `Type u`, and `attack0`, binding a level `u` of its own, matches on `g.{u}(x)`: its arm reads its argument, typed by a group whose member matches on `g.{1}(x)`, at the group whose member matches on `g.{0}(x)`, under the arm's case equation `g.{u}(x) = wrap(T)`.
const TWO_GROUPS_UNDER_AN_EQUATION_AT_THE_ITEMS_LEVEL: &str = r#"
#{universe_context = {parameter_count = 1}}
induct /Wrap: pub #{level = u + 1} Type
| wrap(T: #{level = u} Type)
end

#{universe_context = {parameter_count = 1, constraints = [u + 1 <= 5]}}
let /g: (b: #BoolType) -> #{node = InductType, universes = {levels = [5]}} /Wrap() =
    (b: #BoolType) =>
        #{goal = #{node = InductType, universes = {levels = [5]}} /Wrap()}
        match b
        | false => #{node = Variant, universes = {levels = [5]}} /Wrap/wrap(#NatType)
        | true => #{node = Variant, universes = {levels = [5]}} /Wrap/wrap(#{level = u} Type)
        end;

#{rec = /m, universe_context = {parameter_count = 1, constraints = [u + 1 <= 5]}}
let /m: (x: #BoolType, k: #NatType) -> #{level = 5} Type =
    (x: #BoolType, k: #NatType) =>
        #{goal = #{level = 5} Type, cases = {family = /Wrap}}
        match (#{universes = {levels = [u]}} /g)(x) | wrap(S) => S end;

#{universe_context = {parameter_count = 1, constraints = [u + 1 <= 5]}}
let /attack0: (x: #BoolType) -> (
    y: (
        (#{universes = {levels = [1]}} /m)(x, 0))) -> (
    (#{universes = {levels = [0]}} /m)(x, 0)) =
    (x: #BoolType) =>
        #{
            goal = (
                y: (
                    (#{universes = {levels = [1]}} /m)(x, 0))) -> (
                (#{universes = {levels = [0]}} /m)(x, 0)), cases = {family = /Wrap}}
        match (#{universes = {levels = [u]}} /g)(x)
        | wrap(T) =>
            (
                y: (
                    (#{universes = {levels = [1]}} /m)(x, 0))) => y
        end;
/std/Bool/True/qed()
"#;

// Two instances of a group are generalized at levels nothing in scope names: `attack0` binds a level and matches on `g` at it, so its arm's case equation is keyed at that level, and the two groups, apart in `g`'s level alone and naming no parameter, are generalized above it, the walk meeting `g` at a level the equation says nothing of, reading the stuck match as written and holding the position. So the identity from one group to the other is refused, and nothing it reads is.
#[test]
fn two_instances_of_a_group_are_generalized_above_every_level_in_scope() {
    let verdicts = core_text_refusals(&fill!(
        "${PROPOSITIONS}\n${TWO_GROUPS_UNDER_AN_EQUATION_AT_THE_ITEMS_LEVEL}",
        PROPOSITIONS,
        TWO_GROUPS_UNDER_AN_EQUATION_AT_THE_ITEMS_LEVEL
    ));

    assert!(mismatched(&verdicts, global("attack0")), "{verdicts:?}");
    for symbol in ["Wrap", "g"] {
        assert!(
            verdicts
                .iter()
                .all(|verdict| verdict.name != Some(global(symbol))),
            "{symbol}: {verdicts:?}"
        );
    }
}
