//! The field's paradoxes put to the certifier alone, as Curios/Core no elaborator writes: a sort at its own level, a universe context with no model, an instance its scheme does not admit, Hurkens' carrier at one level, a proposition over its own sort, an instance's sorts out of place, a proposition taken apart into data, a family reaching itself non-strictly, a level read through a family declared later, and an ordinal applied at its own universe.

use {super::test_support::*, crate::*, curios_common::fill, curios_core::Polarity};

/// Whether `verdicts` refuse the item `symbol` by an error `refused` holds of.
fn refuses(verdicts: &[Refusal], symbol: &str, refused: impl Fn(&Error) -> bool) -> bool {
    verdicts
        .iter()
        .any(|verdict| verdict.name == Some(global(symbol)) && refused(&verdict.error))
}

/// Whether `verdicts` refuse nothing under `symbol`.
fn stands(verdicts: &[Refusal], symbol: &str) -> bool {
    !verdicts
        .iter()
        .any(|verdict| verdict.name == Some(global(symbol)))
}

/// Girard's paradox needs one universe that is its own type: `Type 0` at `Type 0`, a universe at its own parameter, a `Prop` at the `Prop` of its level, and `Prop` at `Type 0`.
const SORTS_AT_THEIR_OWN_LEVEL: &str = r#"
def /tt : Type = Type;
#{universe_context = {parameter_count = 1, constraints = []}}
def /selfsort : #{level = u} Type = #{level = u} Type;
#{universe_context = {parameter_count = 1, constraints = []}}
def /propself : #{level = u} Prop = #{level = u} Prop;
def /propsort : Type = Prop;
def /raised : #{level = 1} Type = Type;
/sys/Bool/False
"#;

/// Each sort is refused at the level of its own type, and `Type 0` stands at `Type 1`.
#[test]
fn no_sort_inhabits_itself_at_any_level() {
    let verdicts = core_text_refusals(&fill!(
        "${PROPOSITIONS}\n${SORTS_AT_THEIR_OWN_LEVEL}",
        PROPOSITIONS,
        SORTS_AT_THEIR_OWN_LEVEL
    ));

    for symbol in ["tt", "selfsort", "propself", "propsort"] {
        assert!(
            refuses(&verdicts, symbol, |error| matches!(
                error,
                Error::Mismatch { .. }
            )),
            "{symbol}: {verdicts:?}"
        );
    }
    assert!(stands(&verdicts, "raised"), "{verdicts:?}");
}

/// Ten sets with no model in the naturals, each a loop through more than one parameter, a maximum or the zero, and three that have one, each a loop above less the constraint that closes it.
const CONTEXTS_WITH_NO_MODEL: &str = r#"
#{universe_context = {parameter_count = 2, constraints = [u + 1 <= v, v <= u]}}
def /twoloop : #NatType = 0;
#{universe_context = {parameter_count = 3, constraints = [u + 1 <= v, v + 1 <= w, w <= u]}}
def /threeloop : #NatType = 0;
#{universe_context = {parameter_count = 2, constraints = [u + 1 <= max(u, v), v <= u]}}
def /maxloop : #NatType = 0;
#{universe_context = {parameter_count = 2, constraints = [max(u + 1, v + 1) <= v]}}
def /maxlower : #NatType = 0;
#{universe_context = {parameter_count = 2, constraints = [u + 1 <= v, v <= 0]}}
def /zeroloop : #NatType = 0;
#{universe_context = {parameter_count = 2, constraints = [1 <= u, u <= 0]}}
def /constloop : #NatType = 0;
#{universe_context = {parameter_count = 1, constraints = [2 <= max(1, u), u <= 1]}}
def /constmax : #NatType = 0;
#{universe_context = {parameter_count = 1, constraints = [u + 1 <= max(u, 0)]}}
def /maxzero : #NatType = 0;
#{universe_context = {parameter_count = 2, constraints = [max(u + 1, 3) <= max(v, 2), v <= u]}}
def /mixed : #NatType = 0;
#{universe_context = {parameter_count = 2, constraints = [max(u + 1, v + 1) <= max(u, v)]}}
def /maxself : #NatType = 0;
#{universe_context = {parameter_count = 3, constraints = [u + 1 <= v, v + 1 <= w]}}
def /chain : #NatType = 0;
#{universe_context = {parameter_count = 2, constraints = [u + 1 <= max(u, v)]}}
def /escapes : #NatType = 0;
#{universe_context = {parameter_count = 2, constraints = [max(u + 1, 3) <= max(v, 2)]}}
def /lifted : #NatType = 0;
/sys/Bool/False
"#;

/// A context assumed is a hypothesis set `entails` answers every level question under, so one with no model is refused before anything is judged under it, wherever its loop runs; each loop less its closing constraint stands.
#[test]
fn a_universe_context_with_no_model_through_several_parameters_is_refused() {
    let verdicts = core_text_refusals(&fill!(
        "${PROPOSITIONS}\n${CONTEXTS_WITH_NO_MODEL}",
        PROPOSITIONS,
        CONTEXTS_WITH_NO_MODEL
    ));

    for symbol in [
        "twoloop",
        "threeloop",
        "maxloop",
        "maxlower",
        "zeroloop",
        "constloop",
        "constmax",
        "maxzero",
        "mixed",
        "maxself",
    ] {
        assert!(
            refuses(&verdicts, symbol, |error| matches!(
                error,
                Error::UnsatisfiableUniverses
            )),
            "{symbol}: {verdicts:?}"
        );
    }
    for symbol in ["chain", "escapes", "lifted"] {
        assert!(stands(&verdicts, symbol), "{symbol}: {verdicts:?}");
    }
}

/// `T@{u, v | u + 1 <= v} : Type v = Type u` read where its constraint fails: at `{0, 0}`, under a reader's `u <= v`, and under a reader's `u = v`; a family whose scheme states `u + 1 <= v`, instantiated by its node at `{0, 0}`; and a family, a record and a definition stating no constraint each read `T@{u, v}` right after an item whose context holds the constraint, so a context left standing would discharge it.
const INSTANCES_BELOW_THEIR_SCHEME: &str = r#"
#{universe_context = {parameter_count = 2, constraints = [u + 1 <= v]}}
def /T : #{level = v} Type = #{level = u} Type;
def /collapse : Type = #{universes = {levels = [0, 0]}} /T;
#{universe_context = {parameter_count = 2, constraints = [u <= v]}}
def /weaker : #{level = v} Type = #{universes = {levels = [u, v]}} /T;
#{universe_context = {parameter_count = 2, constraints = [u <= v, v <= u]}}
def /equal : #{level = v} Type = #{universes = {levels = [u, v]}} /T;
#{universe_context = {parameter_count = 2, constraints = [u + 1 <= v]}}
induct /Big: pub #{level = v} Type
| mk(T: #{level = u} Type)
end
def /node : Type = #{node = InductType, universes = {levels = [0, 0]}} /Big();
#{universe_context = {parameter_count = 2, constraints = [u + 1 <= v]}}
def /before : #NatType = 0;
#{universe_context = {parameter_count = 2, constraints = []}}
induct /F: pub #{level = v + 1} Type
| f(x: #{universes = {levels = [u, v]}} /T)
end
#{universe_context = {parameter_count = 2, constraints = [u + 1 <= v]}}
def /before2 : #NatType = 0;
#{universe_context = {parameter_count = 2, constraints = []}}
struct /S: pub #{level = v + 1} Type { x: #{universes = {levels = [u, v]}} /T }
#{universe_context = {parameter_count = 2, constraints = [u + 1 <= v]}}
def /before3 : #NatType = 0;
#{universe_context = {parameter_count = 2, constraints = []}}
def /after : #{level = v + 1} Type = #{universes = {levels = [u, v]}} /T;
def /fits : #{level = 1} Type = #{universes = {levels = [0, 1]}} /T;
/sys/Bool/False
"#;

/// An instance chosen to collapse two levels is refused wherever it is read, under the reader's own context and none left by an item before it, the node of a family whose scheme states the constraint included; `T@{0, 1}` stands.
#[test]
fn an_instance_is_held_to_its_scheme_under_the_readers_own_context() {
    let verdicts = core_text_refusals(&fill!(
        "${PROPOSITIONS}\n${INSTANCES_BELOW_THEIR_SCHEME}",
        PROPOSITIONS,
        INSTANCES_BELOW_THEIR_SCHEME
    ));

    for symbol in ["collapse", "weaker", "equal", "node", "F", "S", "after"] {
        assert!(
            refuses(&verdicts, symbol, |error| matches!(
                error,
                Error::UniverseInstance { .. }
            )),
            "{symbol}: {verdicts:?}"
        );
    }
    assert!(stands(&verdicts, "fits"), "{verdicts:?}");
}

/// A type taken below its level: a family of `Type 1`s claimed as one of `Type 0`s, a function over `Type 0` whose results its caller sizes handed to a parameter over `Type 1`, a proposition claimed a type, and a proposition over every proposition claimed one of them.
const LOWERED: &str = r#"
def /codomain : (x: #NatType) -> Type = (x: #NatType) => Type;
def /g : (A: Type) -> Type = (A: Type) => (x: A) -> A;
def /domain : (A: #{level = 1} Type) -> Type = /g;
def /proptype : Type = /sys/Bool/False;
def /propdown : Prop = (A: Prop) -> A;
def /upward : (x: #NatType) -> #{level = 1} Type = (x: #NatType) => Type;
/sys/Bool/False
"#;

/// Cumulativity lifts a codomain and never lowers one, compares a domain by conversion, and takes no proposition where a type is wanted: `/domain` is the shape that would size `g(Type 0)`, a `Type 1`, at `Type 0`. A family lifted upward stands.
#[test]
fn cumulativity_takes_no_type_to_a_lower_level() {
    let verdicts = core_text_refusals(&fill!("${PROPOSITIONS}\n${LOWERED}", PROPOSITIONS, LOWERED));

    for symbol in ["codomain", "domain", "proptype", "propdown"] {
        assert!(
            refuses(&verdicts, symbol, |error| matches!(
                error,
                Error::Mismatch { .. }
            )),
            "{symbol}: {verdicts:?}"
        );
    }
    assert!(stands(&verdicts, "upward"), "{verdicts:?}");
}

/// The four products Hurkens' paradox reads off its carrier, each claimed at the level of the types it quantifies over, as `xboard/archive/formation/2026_11_02_a_group_met_as_a_bare_projection_is_checked_under_the_enclosing_declarations_constraints_and_read_under_the_readers/`'s witness reads them: `(A: Type) -> A`, the universe `U` of System U−, a product over the predicates on a `Type 1` and one over a `Type 1`; then each a level up, where it stands.
const HURKENS_CARRIER: &str = r#"
def /bottom : Type = (A: Type) -> A;
def /universe : Type =
    (X: Type, f: (t: (s: (s2: X) -> Type) -> Type) -> X) -> (s3: (s4: X) -> Type) -> Type;
def /over : (S: #{level = 1} Type, F: (p: (s: S) -> Type) -> Type) -> Type =
    (S: #{level = 1} Type, F: (p: (s: S) -> Type) -> Type) => (p: (s: S) -> Type) -> F(p);
def /pi : (S: #{level = 1} Type, F: (x: S) -> Type) -> Type =
    (S: #{level = 1} Type, F: (x: S) -> Type) => (x: S) -> F(x);
def /bottomUp : #{level = 1} Type = (A: Type) -> A;
def /universeUp : #{level = 1} Type =
    (X: Type, f: (t: (s: (s2: X) -> Type) -> Type) -> X) -> (s3: (s4: X) -> Type) -> Type;
def /overUp : (S: #{level = 1} Type, F: (p: (s: S) -> Type) -> Type) -> #{level = 1} Type =
    (S: #{level = 1} Type, F: (p: (s: S) -> Type) -> Type) => (p: (s: S) -> Type) -> F(p);
def /piUp : (S: #{level = 1} Type, F: (x: S) -> Type) -> #{level = 1} Type =
    (S: #{level = 1} Type, F: (x: S) -> Type) => (x: S) -> F(x);
/sys/Bool/False
"#;

/// A product stands a level above what it quantifies over, so none of the four the paradox needs is impredicative, and each stands one level up.
#[test]
fn hurkens_carrier_stands_a_level_above_the_types_it_quantifies_over() {
    let verdicts = core_text_refusals(&fill!(
        "${PROPOSITIONS}\n${HURKENS_CARRIER}",
        PROPOSITIONS,
        HURKENS_CARRIER
    ));

    for symbol in ["bottom", "universe", "over", "pi"] {
        assert!(
            refuses(&verdicts, symbol, |error| matches!(
                error,
                Error::Mismatch { .. }
            )),
            "{symbol}: {verdicts:?}"
        );
    }
    for symbol in ["bottomUp", "universeUp", "overUp", "piUp"] {
        assert!(stands(&verdicts, symbol), "{symbol}: {verdicts:?}");
    }
}

/// Hurkens' impredicative pair `{P: Prop, p: P}` claimed a proposition, and the same pair as a proposition's constructor, as a constructor whose payload an index pins, and as a proposition's field quantifying over every proposition; then the constructor a level up, where it stands.
const PROPOSITIONS_OVER_THEIR_SORT: &str = r#"
def /pair : Prop = {P: Prop, p: P};
induct /I: pub Prop
| i(A: Prop, a: A)
end
induct /J: (A: Prop) -> pub Prop
| j(A: Prop): (A)
end
struct /S: pub Prop { f: (A: Prop) -> (a: A) -> A }
induct /Raised: pub #{level = 1} Prop
| i(A: Prop, a: A)
end
/sys/Bool/False
"#;

/// `Prop` is predicative: a record of a proposition and its proof is a `Type 1`, and a declared proposition is sized as a type is, a payload its index pins and a proof-valued field among the domains it bounds. A large elimination out of `/I` and Abel and Coquand's cast need the declarations at `Prop 0`.
#[test]
fn a_proposition_quantifying_over_propositions_stands_a_level_above_them() {
    let verdicts = core_text_refusals(&fill!(
        "${PROPOSITIONS}\n${PROPOSITIONS_OVER_THEIR_SORT}",
        PROPOSITIONS,
        PROPOSITIONS_OVER_THEIR_SORT
    ));

    assert!(
        refuses(&verdicts, "pair", |error| matches!(
            error,
            Error::Mismatch { .. }
        )),
        "{verdicts:?}"
    );
    for symbol in ["I", "J", "S"] {
        assert!(
            refuses(&verdicts, symbol, |error| matches!(
                error,
                Error::Oversized { .. }
            )),
            "{symbol}: {verdicts:?}"
        );
    }
    assert!(stands(&verdicts, "Raised"), "{verdicts:?}");
}

/// `Sel@{q0, q1}(A: Sort q0, B: Sort q1) : Sort q1 = B`, a declaration leaving two sorts to its caller, read at `{Prop, Type}` over `Nat`, where irrelevance would make `0` and `1` one, and at `{Type, Prop}` over `True`, where it does make `qed` one with itself.
const TWO_SORTS_LEFT_TO_A_CALLER: &str = r#"
#{universe_context = {parameter_count = 0, quality_count = 2, constraints = []}}
def /Sel : (A: Sort, B: #{quality = Param(1)} Sort) -> #{quality = Param(1)} Sort =
    (A: Sort, B: #{quality = Param(1)} Sort) => B;
def /swap : (P: (x: (#{universes = {qualities = [Prop, Type]}} /Sel)(/sys/Bool/True, #NatType)) -> Type) -> (h: P(0)) -> P(1) =
    (P: (x: (#{universes = {qualities = [Prop, Type]}} /Sel)(/sys/Bool/True, #NatType)) -> Type) => (h: P(0)) => h;
def /kept : (P: (x: (#{universes = {qualities = [Type, Prop]}} /Sel)(#NatType, /sys/Bool/True)) -> Type) -> (h: P(#{node = Variant} /sys/Bool/True/qed())) -> P(#{node = Variant} /sys/Bool/True/qed()) =
    (P: (x: (#{universes = {qualities = [Type, Prop]}} /Sel)(#NatType, /sys/Bool/True)) -> Type) => (h: P(#{node = Variant} /sys/Bool/True/qed())) => h;
/sys/Bool/False
"#;

/// A type known for a proposition by its declaration is read at the qualities its instance states, each in the place its declaration binds it, so `Sel@{Prop, Type}(True, Nat)` is `Nat`, no proposition, and `/swap` is refused.
#[test]
fn an_instance_states_each_sort_where_its_declaration_binds_it() {
    let verdicts = core_text_refusals(&fill!(
        "${PROPOSITIONS}\n${TWO_SORTS_LEFT_TO_A_CALLER}",
        PROPOSITIONS,
        TWO_SORTS_LEFT_TO_A_CALLER
    ));

    assert!(
        refuses(&verdicts, "swap", |error| matches!(
            error,
            Error::Mismatch { .. }
        )),
        "{verdicts:?}"
    );
    for symbol in ["Sel", "kept"] {
        assert!(stands(&verdicts, symbol), "{symbol}: {verdicts:?}");
    }
}

/// Berardi's route without a classical axiom: `Two : Prop | a | b` computes a type, inhabited at `a` and empty at `b`, and the closing term crosses from one to the other on the two proofs being one.
const TWO_PROOFS_TWO_TYPES: &str = r#"
induct /E: pub Type
end
induct /U: pub Type
| u()
end
induct /Two: pub Prop
| a()
| b()
end
def /T : (p: #{node = InductType} /Two()) -> Type =
    (p: #{node = InductType} /Two()) =>
        #{goal = Type, cases = {family = /Two}}
        match p
        | a() => #{node = InductType} /U()
        | b() => #{node = InductType} /E()
        end;
(let h: (x: /T(#{node = Variant} /Two/a())) -> /T(#{node = Variant} /Two/b()) =
    (x: /T(#{node = Variant} /Two/a())) => x;
    #{goal = /sys/Bool/False, cases = {family = /E}}
    match h(#{node = Variant} /U/u())
    end)
"#;

/// The large-elimination guard refuses `/T`, and nothing else is refused: the closing term types at `False` once `/T` is admitted.
#[test]
fn two_constructors_of_a_proposition_compute_no_type_a_coercion_could_cross() {
    let verdicts = core_text_refusals(&fill!(
        "${PROPOSITIONS}\n${TWO_PROOFS_TWO_TYPES}",
        PROPOSITIONS,
        TWO_PROOFS_TWO_TYPES
    ));

    assert!(
        matches!(
            &verdicts[..],
            [Refusal { name: Some(name), error: Error::LargeElimination(family) }]
                if *name == global("T") && *family == global("Two")
        ),
        "{verdicts:?}"
    );
}

/// A proposition holding a boolean no index pins, read out into data and through it into a type, inhabited at `true` and empty at `false`, crossed by the closing term on `mk(true)` and `mk(false)` being one proof; the same payload under a constructor in its target, which pins it no more; and a payload its index does pin, read out where it stands.
const UNPINNED_PAYLOADS: &str = r#"
induct /E: pub Type
end
induct /U: pub Type
| u()
end
induct /W: pub Type
| w(n: #BoolType)
end
induct /Bx: pub Prop
| mk(n: #BoolType)
end
induct /Under: (x: #{node = InductType} /W()) -> pub Prop
| mk(n: #BoolType): (#{node = Variant} /W/w(n))
end
induct /Pin: (n: #BoolType) -> pub Prop
| mk(n: #BoolType): (n)
end
def /T : (b: #BoolType) -> Type =
    (b: #BoolType) =>
        #{goal = Type}
        match b
        | false => #{node = InductType} /E()
        | true => #{node = InductType} /U()
        end;
def /read : (p: #{node = InductType} /Bx()) -> #BoolType =
    (p: #{node = InductType} /Bx()) =>
        #{goal = #BoolType, cases = {family = /Bx}}
        match p
        | mk(n) => n
        end;
def /readUnder : (x: #{node = InductType} /W(), p: #{node = InductType} /Under()(x)) -> #BoolType =
    (x: #{node = InductType} /W(), p: #{node = InductType} /Under()(x)) =>
        #{goal = #BoolType, cases = {family = /Under}} match p
        | mk(n) => n
        end;
def /readPin : (b: #BoolType, p: #{node = InductType} /Pin()(b)) -> #BoolType =
    (b: #BoolType, p: #{node = InductType} /Pin()(b)) =>
        #{goal = #BoolType, cases = {family = /Pin, stated = #{node = InductType} /Pin()(b)}} match p
        | mk(n) => n
        end;
(let h: (x: /T(/read(#{node = Variant} /Bx/mk(true)))) -> /T(/read(#{node = Variant} /Bx/mk(false))) =
    (x: /T(/read(#{node = Variant} /Bx/mk(true)))) => x;
    #{goal = /sys/Bool/False, cases = {family = /E}}
    match h(#{node = Variant} /U/u())
    end)
"#;

/// A proposition is taken apart into data only where its index targets pin every payload, a target being the payload itself and nothing built around it: `/read` and `/readUnder` are refused, `/readPin`, stating the instance its payload is read off, stands, and the closing term types at `False` once `/read` is admitted.
#[test]
fn a_payload_no_index_pins_is_read_out_of_no_proposition() {
    let verdicts = core_text_refusals(&fill!(
        "${PROPOSITIONS}\n${UNPINNED_PAYLOADS}",
        PROPOSITIONS,
        UNPINNED_PAYLOADS
    ));

    assert!(
        matches!(
            &verdicts[..],
            [
                Refusal { name: Some(read), error: Error::LargeElimination(bx) },
                Refusal { name: Some(under), error: Error::LargeElimination(family) },
            ] if *read == global("read")
                && *bx == global("Bx")
                && *under == global("readUnder")
                && *family == global("Under")
        ),
        "{verdicts:?}"
    );
}

/// Coquand and Paulin's family `c(((CP) -> Prop) -> Prop)` at `Type 1` and at `Prop 1`, its twin through an empty type, a parameter whose stated `Strict` its use contradicts, and an occurrence behind a stuck match, a projection of a tuple of types, a `let` and a family applied on the spot; then an infinitely branching tree, which is strictly positive.
const NOT_STRICTLY_POSITIVE: &str = r#"
induct /E: pub Type
end
induct /CP: pub #{level = 1} Type
| c(f: (g: (x: #{node = InductType} /CP()) -> Prop) -> Prop)
end
induct /CPProp: pub #{level = 1} Prop
| c(f: (g: (x: #{node = InductType} /CPProp()) -> Prop) -> Prop)
end
induct /NN: pub Type
| c(f: (g: (x: #{node = InductType} /NN()) -> #{node = InductType} /E()) -> #{node = InductType} /E())
end
#{polarities = [Strict]}
induct /W(X: Type): pub Type
| w(f: (x: X) -> #{node = InductType} /E())
end
induct /UsesW: pub Type
| c(x: #{node = InductType} /W(#{node = InductType} /UsesW()))
end
induct /StuckMatch: pub Type
| c(b: #BoolType, x: #{goal = Type} match b | false => #{node = InductType} /E() | true => (y: #{node = InductType} /StuckMatch()) -> #{node = InductType} /E() end)
end
induct /Projected: pub Type
| c(x: ((y: #{node = InductType} /Projected()) -> #{node = InductType} /E(), #NatType).0)
end
induct /LetBound: pub Type
| c(x: (let T: Type = (y: #{node = InductType} /LetBound()) -> #{node = InductType} /E(); T))
end
induct /Applied: pub Type
| c(x: ((T: Type) => (y: T) -> #{node = InductType} /E())(#{node = InductType} /Applied()))
end
induct /Branching: pub Type
| leaf()
| node(f: (n: #NatType) -> #{node = InductType} /Branching())
end
/sys/Bool/False
"#;

/// Each family is refused at the polarity it reaches itself at, a `Strict` vector its entry states being read by nothing: a merely positive occurrence, as Cantor's argument needs, at `Pos`; through `/W`'s parameter at the `Neg` the certifier computed; behind a stuck match, read through the arm that holds it left of an arrow, at `Neg`; and through what reduction leaves of a projection, a `let` and an application at `Neg`.
#[test]
fn a_family_reaching_itself_through_any_non_strict_shape_is_refused() {
    let verdicts = core_text_refusals(&fill!(
        "${PROPOSITIONS}\n${NOT_STRICTLY_POSITIVE}",
        PROPOSITIONS,
        NOT_STRICTLY_POSITIVE
    ));

    for (symbol, reached) in [
        ("CP", Polarity::Pos),
        ("CPProp", Polarity::Pos),
        ("NN", Polarity::Pos),
        ("UsesW", Polarity::Neg),
        ("StuckMatch", Polarity::Neg),
        ("Projected", Polarity::Neg),
        ("LetBound", Polarity::Neg),
        ("Applied", Polarity::Neg),
    ] {
        assert!(
            refuses(&verdicts, symbol, |error| matches!(
                error,
                Error::NotPositive { name, polarity, .. }
                    if *name == global(symbol) && *polarity == reached
            )),
            "{symbol}: {verdicts:?}"
        );
    }
    for symbol in ["W", "Branching"] {
        assert!(stands(&verdicts, symbol), "{symbol}: {verdicts:?}");
    }
}

/// `A@{u} | a(b: B@{u})` declared before `B@{u} | b(T: Type u)`, which holds its level, an `A@{1}` taken at `A@{0}`, and the `Type 0` stored in it read back out as a `Type 0`: Girard's collapse, were `A` read irrelevant for want of a vector filed for `B` when `A` was judged.
const LEVEL_THROUGH_A_LATER_FAMILY: &str = r#"
#{universe_context = {parameter_count = 1, constraints = []}}
induct /A: pub #{level = u + 1} Type
| a(b: #{node = InductType, universes = {levels = [u]}} /B())
end
#{universe_context = {parameter_count = 1, constraints = []}}
induct /B: pub #{level = u + 1} Type
| b(T: #{level = u} Type)
end
def /lower : (x: #{node = InductType, universes = {levels = [1]}} /A()) -> #{node = InductType, universes = {levels = [0]}} /A() =
    (x: #{node = InductType, universes = {levels = [1]}} /A()) => x;
def /small : Type =
    #{goal = Type, cases = {family = /A}}
    match
        /lower(
            #{node = Variant, universes = {levels = [1]}}
            /A/a(
                #{node = Variant, universes = {levels = [1]}}
                /B/b(Type)
            )
        )
    | a(b) =>
        #{goal = Type, cases = {family = /B}}
        match b
        | b(T) => T
        end
    end;
/sys/Bool/False
"#;

/// A family no vector is filed for yet is read invariant in every level, so `A` holds the level `B` holds and the coercion is refused; `/small` is refused for nothing of its own.
#[test]
fn a_level_reaching_a_family_declared_later_is_compared_as_that_family_holds_it() {
    let verdicts = core_text_refusals(&fill!(
        "${PROPOSITIONS}\n${LEVEL_THROUGH_A_LATER_FAMILY}",
        PROPOSITIONS,
        LEVEL_THROUGH_A_LATER_FAMILY
    ));

    assert!(
        refuses(&verdicts, "lower", |error| matches!(
            error,
            Error::Mismatch { .. }
        )),
        "{verdicts:?}"
    );
    assert!(stands(&verdicts, "small"), "{verdicts:?}");
}

/// An ordinal whose limit quantifies over `Type 0`, declared at `Type 0` and at `Type 1`, a recursion on what the limit returns when applied at the ordinal's own type, answering a datum so that no descent is asked of it and its typing alone refuses it, a proof recursing on a predecessor no arm rules zero out for, and the same recursion under an arm for zero; closed with the second recursion.
const ORDINALS: &str = r#"
induct /O0: pub Type
| l(f: (A: Type) -> (a: A) -> A)
end
induct /O1: pub #{level = 1} Type
| l(f: (A: Type) -> (a: A) -> A)
end
#{rec = /down, inhabitant = () => (o: #{node = InductType} /O1()) => 0}
def /down : (o: #{node = InductType} /O1()) -> #NatType =
    (o: #{node = InductType} /O1()) =>
        #{goal = #NatType, cases = {family = /O1}} match o
        | l(f) =>
            /down(f(#{node = InductType} /O1())(o))
        end;
def /pred : (n: #NatType) -> #NatType = (n: #NatType) => #NatSub(n, 1);
#{rec = /spin}
def /spin : (n: #NatType) -> /sys/Bool/False =
    (n: #NatType) => /spin(/pred(n));
#{rec = /count}
def /count : (n: #NatType) -> /sys/Bool/True =
    (n: #NatType) =>
        #{goal = /sys/Bool/True}
        match n
        | 0 => #{node = Variant} /sys/Bool/True/qed()
        | _ => /count(/pred(n))
        end;
/spin(0)
"#;

/// The limit is sized under its family, so `/O0` is refused where it is declared and `/O1`'s limit takes no `/O1`; a predecessor read through a definition grades below its argument only under an arm that rules zero out, so `/spin` does not descend and `/count` stands.
#[test]
fn an_ordinal_over_its_own_universe_is_refused_where_it_is_sized_or_applied() {
    let verdicts = core_text_refusals(&fill!(
        "${PROPOSITIONS}\n${ORDINALS}",
        PROPOSITIONS,
        ORDINALS
    ));

    assert!(
        refuses(&verdicts, "O0", |error| matches!(
            error,
            Error::Oversized { .. }
        )),
        "{verdicts:?}"
    );
    assert!(
        refuses(&verdicts, "down", |error| matches!(
            error,
            Error::Mismatch { .. }
        )),
        "{verdicts:?}"
    );
    assert!(
        refuses(&verdicts, "spin", |error| matches!(
            error,
            Error::NoValue { .. }
        )),
        "{verdicts:?}"
    );
    for symbol in ["O1", "count"] {
        assert!(stands(&verdicts, symbol), "{symbol}: {verdicts:?}");
    }
}

/// `Small@{u, v | u + 1 <= v} : Type v = Type u` handed back by `named`, a sibling naming it at the group's own instance, so `named@{0, 0}` would be `Type 0` at `Type 0`; and `shifted`, a member naming its sibling at another instance, `Smaller@{v, v}`.
const A_GROUP_READ_THROUGH_A_SIBLING: &str = r#"
#{rec = /Small, universe_context = {parameter_count = 2, constraints = [u + 1 <= v]}}
def /Small : #{level = v} Type = #{level = u} Type;
#{rec = /Small, universe_context = {parameter_count = 2, constraints = [u + 1 <= v]}}
def /named : #{level = v} Type = #{universes = {levels = [u, v]}} /Small;
def /collapse : #{level = 0} Type = #{universes = {levels = [0, 0]}} /named;
def /fits : #{level = 1} Type = #{universes = {levels = [0, 1]}} /named;
#{rec = /Smaller, universe_context = {parameter_count = 2, constraints = [u + 1 <= v]}}
def /Smaller : #{level = v} Type = #{level = u} Type;
#{rec = /Smaller, universe_context = {parameter_count = 2, constraints = [u + 1 <= v]}}
def /shifted : #{level = v} Type = #{universes = {levels = [v, v]}} /Smaller;
/sys/Bool/False
"#;

/// A member named through its sibling is read at the instance a reader states of the declaration that holds its group, held to that declaration's constraints: `named@{0, 0}` is refused for its instance and `named@{0, 1}` stands. A group binds no universe, so inside it a member at any instance but the group's own names no declaration in scope.
#[test]
fn a_member_named_through_its_sibling_is_held_to_its_items_scheme() {
    let verdicts = core_text_refusals(&fill!(
        "${PROPOSITIONS}\n${A_GROUP_READ_THROUGH_A_SIBLING}",
        PROPOSITIONS,
        A_GROUP_READ_THROUGH_A_SIBLING
    ));

    assert!(
        refuses(&verdicts, "collapse", |error| matches!(
            error,
            Error::UniverseInstance { .. }
        )),
        "{verdicts:?}"
    );
    assert!(
        refuses(&verdicts, "Smaller", |error| matches!(
            error,
            Error::Undeclared(name) if *name == global("Smaller")
        )),
        "{verdicts:?}"
    );
    assert!(stands(&verdicts, "Small"), "{verdicts:?}");
    assert!(stands(&verdicts, "fits"), "{verdicts:?}");
}

/// `A`'s case holds a `B` at a λ that takes an `A` apart and then the `B` proof inside it, whose case pins its index to the function it carries: typing the payload types the λ, its inner arm solves `k` to the λ itself, and binding the solution types the λ again.
const A_FAMILY_WHOSE_PAYLOAD_TYPES_ITSELF_THROUGH_AN_INDEX: &str = r#"
induct /B(T: Prop): (x: T) -> pub Prop
| c(k: T): (k)
end
induct /A: pub Prop
| mk(b: #{node = InductType} /B((a: #{node = InductType} /A()) -> #{node = InductType} /sys/Bool/False())(
    (a: #{node = InductType} /A()) =>
        #{goal = #{node = InductType} /sys/Bool/False(), cases = {family = /A}}
        match a
        | mk(b2) =>
            #{goal = #{node = InductType} /sys/Bool/False(), cases = {family = /B}}
            match b2
            | c(k) =>
                k(a)
            end
        end
))
end
/sys/Bool/True/qed()
"#;

/// [`A_FAMILY_WHOSE_PAYLOAD_TYPES_ITSELF_THROUGH_AN_INDEX`] with `A` given a parameter `P` its λ answers at, so the λ names a local: the family's parameter, which stands as it stood at every turn of the regress.
const A_FAMILY_WHOSE_PAYLOAD_TYPES_ITSELF_OVER_ITS_PARAMETER: &str = r#"
induct /B(T: Prop): (x: T) -> pub Prop
| c(k: T): (k)
end
induct /A(P: Prop): pub Prop
| mk(b: #{node = InductType} /B((a: #{node = InductType} /A(P)) -> P)(
    (a: #{node = InductType} /A(P)) =>
        #{goal = P, cases = {family = /A}}
        match a
        | mk(b2) =>
            #{goal = P, cases = {family = /B}}
            match b2
            | c(k) =>
                k(a)
            end
        end
))
end
/sys/Bool/True/qed()
"#;

/// [`A_FAMILY_WHOSE_PAYLOAD_TYPES_ITSELF_THROUGH_AN_INDEX`] with `B` declared in `A`'s group and indexed by a function of `A`, which is refused of the item as indexed by its group too.
const A_GROUP_WHOSE_PAYLOAD_TYPES_ITSELF_THROUGH_AN_INDEX: &str = r#"
#{rec = /A}
induct /A: pub Prop
| mk(b: #{node = InductType} /B()(
    (a: #{node = InductType} /A()) =>
        #{goal = #{node = InductType} /sys/Bool/False(), cases = {family = /A}}
        match a
        | mk(b2) =>
            #{goal = #{node = InductType} /sys/Bool/False(), cases = {family = /B}}
            match b2
            | c(k) =>
                k(a)
            end
        end
))
end
#{rec = /A}
induct /B: (f: (a: #{node = InductType} /A()) -> #{node = InductType} /sys/Bool/False()) -> pub Prop
| c(k: (a: #{node = InductType} /A()) -> #{node = InductType} /sys/Bool/False()): (k)
end
/sys/Bool/True/qed()
"#;

/// The payload of [`A_FAMILY_WHOSE_PAYLOAD_TYPES_ITSELF_THROUGH_AN_INDEX`] with its proof kept in a pair, so that what the inner match takes apart is no variable.
const A_FAMILY_WHOSE_PAYLOAD_TYPES_ITSELF_THROUGH_A_PAIR: &str = r#"
induct /B(T: Prop): (x: T) -> pub Prop
| c(k: T): (k)
end
induct /A: pub Prop
| mk(p: {held: #{node = InductType} /B((a: #{node = InductType} /A()) -> #{node = InductType} /sys/Bool/False())(
    (a: #{node = InductType} /A()) =>
        #{goal = #{node = InductType} /sys/Bool/False(), cases = {family = /A}}
        match a
        | mk(p2) =>
            #{goal = #{node = InductType} /sys/Bool/False(), cases = {family = /B}}
            match p2.0
            | c(k) =>
                k(a)
            end
        end
), n: #NatType})
end
/sys/Bool/True/qed()
"#;

/// `A`'s second case holds a `B` at a λ that takes the `A` beside it apart and then the `B` inside that one: typing the λ over one payload types its like over the next, another term at each turn.
const A_FAMILY_WHOSE_PAYLOAD_TYPES_ITS_LIKE_AT_EACH_PAYLOAD: &str = r#"
induct /B(T: Type): (x: T) -> pub Type
| c(k: T): (k)
end
induct /A: pub Type
| leaf()
| mk(a: #{node = InductType} /A(), b: #{node = InductType} /B((n: #NatType) -> #NatType)(
    (n: #NatType) =>
        #{goal = #NatType, cases = {family = /A}}
        match a
        | leaf() => n
        | mk(a2, b2) =>
            #{goal = #NatType, cases = {family = /B}}
            match b2
            | c(k) =>
                k(n)
            end
        end
))
end
/sys/Bool/True/qed()
"#;

// An entry that reads its own item's cases is refused before it is judged. An arm takes the indices of its scrutinee's type as typed where that type was formed, and those of a type read off this item's entries are not typed yet.
#[test]
fn a_payload_that_takes_its_own_family_apart_is_refused_unjudged() {
    for module in [
        A_FAMILY_WHOSE_PAYLOAD_TYPES_ITSELF_THROUGH_AN_INDEX,
        A_GROUP_WHOSE_PAYLOAD_TYPES_ITSELF_THROUGH_AN_INDEX,
        A_FAMILY_WHOSE_PAYLOAD_TYPES_ITSELF_OVER_ITS_PARAMETER,
        A_FAMILY_WHOSE_PAYLOAD_TYPES_ITSELF_THROUGH_A_PAIR,
        A_FAMILY_WHOSE_PAYLOAD_TYPES_ITS_LIKE_AT_EACH_PAYLOAD,
    ] {
        let verdicts =
            core_text_refusals(&fill!("${PROPOSITIONS}\n${module}", PROPOSITIONS, module));
        let refused = verdicts
            .iter()
            .filter(|verdict| verdict.name == Some(global("A")))
            .collect::<Vec<_>>();

        assert!(
            matches!(&refused[..], [verdict] if matches!(verdict.error, Error::ReadsItsGroup { .. })),
            "{verdicts:?}"
        );
    }
}

/// `a`'s index is `spin(3)`, and the equation solves `b` to a match on `a` itself, so `spin(3)` holds in the arm for that match and one more. Taken apart, the index of the last match on `a` would solve `j` to the match on `a`, whose own arm would solve its `j` to the same.
const A_NUMBER_SOLVED_TO_A_MATCH_ON_WHAT_IT_INDEXES: &str = r#"
induct /Same: (#NatType, #NatType) -> pub Prop
| same(x: #NatType): (x, x)
end
induct /Kept: (#NatType) -> Type
| kept(j: #NatType): (#NatAdd(j, 1))
end
#{rec = /spin, inhabitant = () => (n: #NatType) => 0}
def /spin: (n: #NatType) -> #NatType =
    (n: #NatType) => #{goal = #NatType} match n | 0 => /spin(1) | k + 1 => /spin(k) end;
def /f: (
    a: #{node = InductType} /Kept()(/spin(3)),
    e: (b: #NatType) -> #{node = InductType} /Same()(b, #{goal = #NatType, cases = {family = /Kept}} match a | kept(j) => j end),
) -> #NatType =
    (
        a: #{node = InductType} /Kept()(/spin(3)),
        e: (b: #NatType) -> #{node = InductType} /Same()(b, #{goal = #NatType, cases = {family = /Kept}} match a | kept(j) => j end),
    ) =>
        #{goal = #NatType}
        match /spin(3)
        | 0 => 0
        | b + 1 =>
            #{goal = #NatType, cases = {family = /Same, stated = #{node = InductType} /Same()(b, #{goal = #NatType, cases = {family = /Kept}} match a | kept(j) => j end)}}
            match e(b)
            | same(x) => #{goal = #NatType, cases = {family = /Kept}} match a | kept(j) => j end
            end
        end;
/sys/Bool/True/qed()
"#;

/// [`A_NUMBER_SOLVED_TO_A_MATCH_ON_WHAT_IT_INDEXES`] with a function for the number.
const A_FUNCTION_SOLVED_TO_A_MATCH_ON_WHAT_IT_INDEXES: &str = r#"
induct /Box: Type
| box(g: (#NatType) -> #NatType)
end
induct /SameBox: ((#NatType) -> #NatType, (#NatType) -> #NatType) -> pub Prop
| same(g: (#NatType) -> #NatType): (g, g)
end
induct /Fun: (#{node = InductType} /Box()) -> Type
| fun(k: (#NatType) -> #NatType): (/Box/box(k))
end
#{rec = /make, inhabitant = () => (n: #NatType) => #{node = Variant} /Box/box((_: #NatType) => 0)}
def /make: (n: #NatType) -> #{node = InductType} /Box() =
    (n: #NatType) => #{goal = #{node = InductType} /Box()} match n | 0 => /make(1) | k + 1 => /make(k) end;
def /f: (
    a: #{node = InductType} /Fun()(/make(3)),
    e: (g: (#NatType) -> #NatType) -> #{node = InductType} /SameBox()(g, (z: #NatType) => #{goal = #NatType, cases = {family = /Fun}} match a | fun(k) => k(z) end),
) -> #NatType =
    (
        a: #{node = InductType} /Fun()(/make(3)),
        e: (g: (#NatType) -> #NatType) -> #{node = InductType} /SameBox()(g, (z: #NatType) => #{goal = #NatType, cases = {family = /Fun}} match a | fun(k) => k(z) end),
    ) =>
        #{goal = #NatType, cases = {family = /Box}}
        match /make(3)
        | box(g) =>
            #{goal = #NatType, cases = {family = /SameBox, stated = #{node = InductType} /SameBox()(g, (z: #NatType) => #{goal = #NatType, cases = {family = /Fun}} match a | fun(k) => k(z) end)}}
            match e(g)
            | same(h) => #{goal = #NatType, cases = {family = /Fun}} match a | fun(k) => k(0) end
            end
        end;
/sys/Bool/True/qed()
"#;

/// [`A_FUNCTION_SOLVED_TO_A_MATCH_ON_WHAT_IT_INDEXES`] with the matched value answered by a call, so that no local is bound to it and nothing inferred comes back: the function alone does, checked at its type at every turn.
const A_FUNCTION_SOLVED_TO_A_MATCH_ON_A_CALL_IT_INDEXES: &str = r#"
induct /Box: Type
| box(g: (#NatType) -> #NatType)
end
induct /SameBox: ((#NatType) -> #NatType, (#NatType) -> #NatType) -> pub Prop
| same(g: (#NatType) -> #NatType): (g, g)
end
induct /Fun: (#{node = InductType} /Box()) -> Type
| fun(k: (#NatType) -> #NatType): (/Box/box(k))
end
#{rec = /make, inhabitant = () => (n: #NatType) => #{node = Variant} /Box/box((_: #NatType) => 0)}
def /make: (n: #NatType) -> #{node = InductType} /Box() =
    (n: #NatType) => #{goal = #{node = InductType} /Box()} match n | 0 => /make(1) | k + 1 => /make(k) end;
def /f: (
    h: (#NatType) -> #{node = InductType} /Fun()(/make(3)),
    e: (g: (#NatType) -> #NatType) -> #{node = InductType} /SameBox()(g, (z: #NatType) => #{goal = #NatType, cases = {family = /Fun}} match h(0) | fun(k) => k(z) end),
) -> #NatType =
    (
        h: (#NatType) -> #{node = InductType} /Fun()(/make(3)),
        e: (g: (#NatType) -> #NatType) -> #{node = InductType} /SameBox()(g, (z: #NatType) => #{goal = #NatType, cases = {family = /Fun}} match h(0) | fun(k) => k(z) end),
    ) =>
        #{goal = #NatType, cases = {family = /Box}}
        match /make(3)
        | box(g) =>
            #{goal = #NatType, cases = {family = /SameBox, stated = #{node = InductType} /SameBox()(g, (z: #NatType) => #{goal = #NatType, cases = {family = /Fun}} match h(0) | fun(k) => k(z) end)}}
            match e(g)
            | same(w) => #{goal = #NatType, cases = {family = /Fun}} match h(0) | fun(k) => k(0) end
            end
        end;
/sys/Bool/True/qed()
"#;

/// [`A_NUMBER_SOLVED_TO_A_MATCH_ON_WHAT_IT_INDEXES`] with the index a variable, which the last match solves: `j` is `spin(3)` as it was written, and never the successor of `b` it stands for there.
const A_NUMBER_SOLVED_WHOLE_TO_WHAT_LEADS_BACK_TO_IT: &str = r#"
induct /Same: (#NatType, #NatType) -> pub Prop
| same(x: #NatType): (x, x)
end
induct /Kept: (#NatType) -> Type
| kept(j: #NatType): (j)
end
def /low: (n: #NatType) -> #NatType =
    (n: #NatType) => #{goal = #NatType} match n | 0 => 0 | i + 1 => i end;
#{rec = /spin, inhabitant = () => (n: #NatType) => 0}
def /spin: (n: #NatType) -> #NatType =
    (n: #NatType) => #{goal = #NatType} match n | 0 => /spin(1) | k + 1 => /spin(k) end;
def /f: (
    a: #{node = InductType} /Kept()(/spin(3)),
    e: (b: #NatType) -> #{node = InductType} /Same()(b, #{goal = #NatType, cases = {family = /Kept}} match a | kept(j) => /low(j) end),
) -> #NatType =
    (
        a: #{node = InductType} /Kept()(/spin(3)),
        e: (b: #NatType) -> #{node = InductType} /Same()(b, #{goal = #NatType, cases = {family = /Kept}} match a | kept(j) => /low(j) end),
    ) =>
        #{goal = #NatType}
        match /spin(3)
        | 0 => 0
        | b + 1 =>
            #{goal = #NatType, cases = {family = /Same, stated = #{node = InductType} /Same()(b, #{goal = #NatType, cases = {family = /Kept}} match a | kept(j) => /low(j) end)}}
            match e(b)
            | same(x) => #{goal = #NatType, cases = {family = /Kept}} match a | kept(j) => /low(j) end
            end
        end;
/sys/Bool/True/qed()
"#;

// The occurs check tells by names that a value leads to its variable, and an equation between the numbers of a loop shares none with what it answers. Taken apart, such an equation would bring a typing back to itself at every turn. An index that is no variable solves none, and one that is solved is typed as it was written, so each of these is typed once.
#[test]
fn a_match_whose_index_leads_back_to_it_is_typed_once() {
    for module in [
        A_NUMBER_SOLVED_TO_A_MATCH_ON_WHAT_IT_INDEXES,
        A_FUNCTION_SOLVED_TO_A_MATCH_ON_WHAT_IT_INDEXES,
        A_FUNCTION_SOLVED_TO_A_MATCH_ON_A_CALL_IT_INDEXES,
        A_NUMBER_SOLVED_WHOLE_TO_WHAT_LEADS_BACK_TO_IT,
    ] {
        let verdicts =
            core_text_refusals(&fill!("${PROPOSITIONS}\n${module}", PROPOSITIONS, module));

        assert!(!refuses(&verdicts, "f", |_| true), "{verdicts:?}");
    }
}

/// A typing led round: `h` is what `${call}` holds, and the equation solves it to `(z) => F(STEP)`, where `STEP` opens a new `y`, solves `k` to `h(y)`, which computes to `F(STEP)` again, and `m` to that, at whose type it is checked. `${answer}` is what `STEP` ends in, and `${last}` what the arm does.
fn led_round(held: &str, call: &str, answer: &str, last: &str) -> String {
    let taken = fill!(
        "y: #NatType, k: #NatType, p: #{node = InductType} /Same()(k, /un(${call})(y)), m: #NatType, w: #{node = InductType} /W(k)(m)",
        call
    );
    let step = |answer: &str| {
        fill!(
            "(${taken}) => #{goal = #NatType, cases = {family = /Same, stated = #{node = InductType} /Same()(k, /un(${call})(y))}} match p | same(x) => #{goal = #NatType, cases = {family = /W}} match w | c() => ${answer} end end",
            taken,
            call,
            answer
        )
    };
    let solved = fill!("(z: #NatType) => F(${step})", step = step(answer));
    let last = match last {
        "" => fill!("F(${step})", step = step("0")),
        last => last.to_string(),
    };

    fill!(
        r#"
induct /Box: Type
| box(g: (#NatType) -> #NatType)
end
induct /SameFun: ((#NatType) -> #NatType, (#NatType) -> #NatType) -> pub Prop
| same(g: (#NatType) -> #NatType): (g, g)
end
induct /Same: (#NatType, #NatType) -> pub Prop
| same(x: #NatType): (x, x)
end
induct /W(p: #NatType): (#NatType) -> Type
| c(): (p)
end
def /un: (b: #{node = InductType} /Box()) -> (#NatType) -> #NatType =
    (b: #{node = InductType} /Box()) => #{goal = (#NatType) -> #NatType, cases = {family = /Box}} match b | box(g) => g end;
#{rec = /make, inhabitant = () => (n: #NatType) => #{node = Variant} /Box/box((_: #NatType) => 0)}
def /make: (n: #NatType) -> #{node = InductType} /Box() =
    (n: #NatType) => #{goal = #{node = InductType} /Box()} match n | 0 => /make(1) | k + 1 => /make(k) end;
def /f: (${held}F: (q: (${taken}) -> #NatType) -> #NatType, d: (h: (#NatType) -> #NatType) -> #{node = InductType} /SameFun()(h, ${solved})) -> #NatType =
    (${held}F: (q: (${taken}) -> #NatType) -> #NatType, d: (h: (#NatType) -> #NatType) -> #{node = InductType} /SameFun()(h, ${solved})) =>
        #{goal = #NatType, cases = {family = /Box}}
        match ${call}
        | box(h) =>
            #{goal = #NatType, cases = {family = /SameFun, stated = #{node = InductType} /SameFun()(h, ${solved})}}
            match d(h) | same(g) => ${last} end
        end;
"#,
        held,
        taken,
        solved,
        call,
        last
    )
}

/// Typing `F(STEP)` types `STEP`, in whose arm `m` is solved to `F(STEP)` as `W`'s parameter was forced to it, a variable of its own beside it and nothing in it that names one: the same term, whose typing is in progress. The control ends in `h(0)`, which types no `STEP` there.
#[test]
fn a_typing_that_needs_itself_is_refused() {
    let verdicts = |last: &str| {
        core_text_refusals(&fill!(
            "${PROPOSITIONS}\n${module}\n/sys/Bool/True/qed()\n",
            PROPOSITIONS,
            module = led_round("", "/make(3)", "0", last)
        ))
    };

    let refused = verdicts("");
    assert!(
        refuses(&refused, "f", |error| matches!(
            error,
            Error::NeedsItsOwnTyping(_)
        )),
        "{refused:?}"
    );
    let accepted = verdicts("h(0)");
    assert!(!refuses(&accepted, "f", |_| true), "{accepted:?}");
}
