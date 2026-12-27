//! Universe contexts, levels, and the instance an occurrence must state.

use {
    super::test_support::*,
    crate::{test_support::*, *},
    curios_common::{fill, test_support::*},
    curios_core::{Item, ReduceError, UniverseError},
    curios_surface::Spelling,
};

/// The largest offset a level holds.
const TOP: u32 = u32::MAX;

/// `A.{u, v | u + 1 ≤ v} : Type v = Type u`, a universe scheme.
const SCHEME: &str = r#"
#{universe_context = {parameter_count = 2, constraints = [u + 1 <= v]}}
let /A: #{level = v} Type =
    #{level = u} Type;
"#;

/// `E : Type 3 | wrap(T : Type 2)`, `Q(e : E) : Type`, and `f.{u | u + 1 ≤ 2} : (x : Nat) -> E` wrapping `Type u` at `0` and `Type` elsewhere.
const WRAPPED: &str = r#"
induct /E: pub #{level = 3} Type
| wrap(T: #{level = 2} Type)
end

induct /Q: (e: #{node = InductType} /E()) -> pub Type
end

#{universe_context = {parameter_count = 1, constraints = [u + 1 <= 2]}}
let /f: (x: #NatType) -> #{node = InductType} /E() =
    (x: #NatType) =>
        #{goal = #{node = InductType} /E()} match x
        | 0 => #{node = Variant} /E/wrap(#{level = u} Type)
        | _ => #{node = Variant} /E/wrap(Type)
        end;
"#;

/// `carrier.{u} : Type (u + 2)`, which is `stated.{u}`, a recursion of one whose body is `Type (u + 1)`, behind a `let`, and `reads : ${declared} = ${value}`, declared at `u ≤ 0`, reading `carrier` at the instance `5`.
const STORED: &str = r#"
#{rec = /stated, universe_context = {parameter_count = 1}}
let /stated: #{level = u + 2} Type = #{level = u + 1} Type;
#{universe_context = {parameter_count = 1}}
let /carrier: #{level = u + 2} Type =
    let w: #NatType = 0;
    #{universes = {levels = [u]}} /stated;

#{universe_context = {parameter_count = 1, constraints = [u <= 0]}}
let /reads: ${declared} =
    ${value};
"#;

/// `Levelled.{u, v} : Type v | mk()`, `Record.{u, v} : Type v { n: Nat }` and `lifted.{u, v} : Type (v + 1) = Type v`, and `held.{u} : ${claimed}` an occurrence of one of them ([`OCCURRENCES`]).
const LEVELLED_AT: &str = r#"
#{universe_context = {parameter_count = 2}}
induct /Levelled: pub #{level = v} Type
| mk()
end

#{universe_context = {parameter_count = 2}}
struct /Record: pub #{level = v} Type { n: #NatType }

#{universe_context = {parameter_count = 2}}
let /lifted: #{level = v + 1} Type = #{level = v} Type;

#{universe_context = {parameter_count = 1}}
let /held: ${claimed} =
    ${occurrence};
"#;

/// The five nodes that state an instance, each written over [`LEVELLED_AT`]'s declarations at `${levels}`, beside the type it is of at `u, u`.
const OCCURRENCES: [(&str, &str, &str); 5] = [
    (
        "a definition's name",
        "#{level = u + 1} Type",
        "#{universes = {levels = [${levels}]}} /lifted",
    ),
    (
        "a family",
        "#{level = u} Type",
        "#{node = InductType, universes = {levels = [${levels}]}} /Levelled()",
    ),
    (
        "a case of a family",
        "#{node = InductType, universes = {levels = [u, u]}} /Levelled()",
        "#{node = Variant, universes = {levels = [${levels}]}} /Levelled/mk()",
    ),
    (
        "a record's type",
        "#{level = u} Type",
        "#{node = StructType, universes = {levels = [${levels}]}} /Record()",
    ),
    (
        "a value of a record",
        "#{node = StructType, universes = {levels = [u, u]}} /Record()",
        "#{universes = {levels = [${levels}]}} /Record() { 0 }",
    ),
];

/// What the walk refuses of [`LEVELLED_AT`] with `occurrence`, one of [`OCCURRENCES`], at `levels`.
fn occurring_at((claimed, occurrence): (&str, &str), levels: &str) -> Vec<Refusal> {
    text_refusals(&fill!(
        LEVELLED_AT,
        claimed,
        occurrence = fill!(occurrence, levels)
    ))
}

/// Each position of a declaration a level is stated at, `${level}` there, under the scheme `${context}` states: the position, the declaration, and its text.
const LEVEL_AT: [(&str, &str, &str); 6] = [
    (
        "a definition's declared type",
        "held",
        "${context}\nlet /held: #{level = ${level}} Type = #NatType;",
    ),
    (
        "a definition's value",
        "held",
        "${context}\nlet /held: #{level = 2} Type = #{level = ${level}} Type;",
    ),
    (
        "a family's result sort",
        "Levelled",
        "${context}\ninduct /Levelled: pub #{level = ${level}} Type\nend",
    ),
    (
        "a case's payload",
        "Levelled",
        "${context}\ninduct /Levelled: pub #{level = 2} Type\n| mk(T: #{level = ${level}} Type)\nend",
    ),
    (
        "a record's result sort",
        "Record",
        "${context}\nstruct /Record: pub #{level = ${level}} Type {}",
    ),
    (
        "a record's field",
        "Record",
        "${context}\nstruct /Record: pub #{level = 2} Type { T: #{level = ${level}} Type }",
    ),
];

/// The two positions of the term a module closes with, which stands under no scheme: the term, and the type it states.
const LEVEL_AT_THE_CLOSE: [(&str, &str); 2] = [
    (
        "the closing term",
        "#{level = ${level}} Type\n: #{level = 2} Type",
    ),
    (
        "the closing term's type",
        "#NatType\n: #{level = ${level}} Type",
    ),
];

/// `Levelled.{u} : Type (u + 1)`, and `held : ${claimed}` its occurrence at the instance `${instance}`.
const FAMILY_AT: &str = r#"
#{universe_context = {parameter_count = 1}}
induct /Levelled: pub #{level = u + 1} Type
end

let /held: ${claimed} =
    #{node = InductType, universes = {levels = [${instance}]}} /Levelled();
"#;

/// `lift.{u} : Type (u + 1) = Type u`, and `held : ${claimed}` its occurrence at the instance `${instance}`.
const LIFTED_AT: &str = r#"
#{universe_context = {parameter_count = 1}}
let /lift: #{level = u + 1} Type =
    #{level = u} Type;

let /held: ${claimed} =
    #{universes = {levels = [${instance}]}} /lift;
"#;

/// Whether `verdicts` refuse `reads` as a mismatch.
fn reads_mismatched(verdicts: &[Refusal]) -> bool {
    refuses(verdicts, Some("reads"), |error| {
        matches!(error, Error::Mismatch { .. })
    })
}

/// A declaration's universe context is *assumed* while checking it, so an unsatisfiable one is a hypothesis set that proves anything.
///
/// `Certifier::assume_universes` takes the item's own constraints as given, and `entails` answers `≤` questions under them — so a context containing `u + 1 ≤ u` lets every level relation through, and `check_instance` stops discharging anything. Deciding satisfiability is `satisfiable`'s, a second implementation beside the elaborator's solver; this asks whether the walk refuses such a context before assuming it.
#[test]
fn an_unsatisfiable_universe_context_is_refused() {
    let verdicts = text_refusals(
        "#{universe_context = {parameter_count = 1, constraints = [u + 1 <= u]}}\nlet /held: #NatType = 0;",
    );

    assert!(
        refuses(&verdicts, Some("held"), |error| matches!(
            error,
            Error::UnsatisfiableUniverses
        )),
        "the certifier assumed a contradiction as a hypothesis without noticing: {verdicts:?}",
    );
}

/// A constraint may only mention parameters the context declares.
///
/// A context is closed: universe polymorphism belongs to declarations, so there is no enclosing scheme whose parameters a constraint could still reference. One that names `P3` while declaring a single parameter is not a stricter hypothesis but a meaningless one — instantiation substitutes an argument vector of the declared length, and a reference past its end has nothing to become. The elaborator refuses this as an escaping level; the certifier assumes the context, so it must refuse it too.
#[test]
fn a_constraint_naming_an_undeclared_parameter_is_refused() {
    // `x` is the fourth parameter, of a declaration that declares one.
    let verdicts = text_refusals(
        "#{universe_context = {parameter_count = 1, constraints = [x <= u]}}\nlet /held: #NatType = 0;",
    );

    assert!(
        refuses(&verdicts, Some("held"), |error| matches!(
            error,
            Error::UnclosedUniverses
        )),
        "the certifier assumed a constraint about a parameter the declaration does not have: {verdicts:?}",
    );
}

/// A *level* holding an unsolved universe metavariable is elaboration residue, which the walk refuses at its boundary.
///
/// [`UniverseContext::is_closed`] inspects a context's *constraints*, never a level sitting inside a term, and `sort_of` reads `Type(?u)` and answers `Type(?u + 1)` — so without a boundary pass the walk would carry the residue rather than refusing it.
///
/// Without that pass each position below would be certified. The registry ones are the shape the metavariable pass beside them covers: registry data no judgment types. The *definition type* one is sharper, because that position is fully walked — `check_definition` types it and then checks the body against it — so this is not a coverage gap in which terms the walk reaches but the level algebra having no opinion about an unsolved level at all, which is why refusing it belongs at the boundary rather than inside a judgment.
///
/// None is reachable from a surface program, a declaration's levels closing as its elaboration finishes, which is why they are built here, and no other pass asks it: an elaborator that left one is told so by this refusal. An unsolved level is not itself a closed inhabitant of `False`; what it is, is a level every cumulativity question is then decided against, with `entails` answering about a variable that no longer has a solver behind it. The refusal is the safe direction and the one the board row already claims.
///
/// The control is [`a_ground_level_in_the_same_positions_is_accepted`], the same modules at `Type 0`: the pass must refuse residue, not every level.
#[test]
fn a_level_holding_an_unsolved_universe_metavariable_is_refused() {
    let level = "#{id = 0} ?";
    let declared = LEVEL_AT
        .iter()
        .map(|(label, refused, text)| (*label, Some(*refused), fill!(text, context = "", level)));
    let closing = LEVEL_AT_THE_CLOSE
        .iter()
        .map(|(label, text)| (*label, None, fill!(text, level)));
    for (label, refused, text) in declared.chain(closing) {
        let verdicts = text_refusals(&text);

        assert!(
            refuses(&verdicts, refused, |error| matches!(
                error,
                Error::NotCore(_)
            )),
            "{label}: the certifier accepted a module carrying an unsolved universe metavariable: {verdicts:?}",
        );
    }
}

/// Every position a universe context is assumed from refuses a set with no instance in the naturals.
///
/// `curios-cert/src/satisfy.rs` states what an unsatisfiable set buys once assumed: `entails` starts proving whatever it is asked, `check_instance` stops discharging anything, and the universe discipline that keeps the paradox out stops applying. So the clause has to cover every position, not the one it was written for. [`an_unsatisfiable_universe_context_is_refused`] above covers a definition's; these are the rest, each carrying the loop `param 0 + 1 ≤ param 0` and nothing else wrong, and each refused by name:
///
/// - an `induct` registry entry's, assumed by `check_induct_decl` through `at_every_sort`;
/// - a `struct` registry entry's, assumed by `check_struct_decl` the same way;
/// - a recursion's, assumed by `check_rec_group`, which is the declaration's: no other place states a recursion, and the entrypoint's closing term states no context either.
/// - a definition's that leaves a sort to its caller, where `at_every_sort` assumes it once per assignment.
///
/// The control is each fixture with an empty constraint set, which stands.
#[test]
fn every_position_a_universe_context_is_assumed_from_refuses_a_loop() {
    let sites = [
        (
            "an `induct` registry entry",
            "Levelled",
            "#{universe_context = {parameter_count = 1${constraints}}}\ninduct /Levelled: pub Type\nend",
        ),
        (
            "a `struct` registry entry",
            "Record",
            "#{universe_context = {parameter_count = 1${constraints}}}\nstruct /Record: pub Type {}",
        ),
        (
            "a top-level `rec` group",
            "held",
            "#{rec = /held, universe_context = {parameter_count = 1${constraints}}}\nlet /held: #NatType = 0;",
        ),
        (
            "a definition leaving a sort open",
            "held",
            "#{universe_context = {parameter_count = 1, quality_count = 1${constraints}}}\nlet /held: #NatType = 0;",
        ),
    ];
    let program = |site: &str, constraints: &str| {
        fill!("${site}\n0\n: #NatType", site = fill!(site, constraints))
    };
    for (label, refused, site) in sites {
        let looping = ", constraints = [u + 1 <= u]";
        let verdicts = text_refusals(&program(site, looping));
        assert!(
            refuses(&verdicts, Some(refused), |error| matches!(
                error,
                Error::UnsatisfiableUniverses
            )),
            "{label}: the walk assumed a set with no instance in the naturals: {verdicts:?}",
        );
        assert_eq!(
            text_refusals(&program(site, "")),
            Vec::new(),
            "{label}: the same fixture stating no constraint was refused",
        );
    }
}

/// A sort whose quality is open: a metavariable elaboration left, and a parameter no context binds. The sort a family or a record is declared into can be neither ([`GroundSort`](curios_core::GroundSort)).
///
/// Every rule that reads a sort reads which of `Prop` and `Type` it is: irrelevance, the large-elimination guard, the totality an erased position owes. One that states neither has no answer any of them may take, so the certifier judges a term only once each of its sorts states one. Neither module is reachable from a surface program, so only these fixtures put the refusal to the test; the control is [`a_ground_level_in_the_same_positions_is_accepted`].
#[test]
fn a_sort_stating_neither_prop_nor_type_is_refused() {
    for (quality, sort) in [
        ("a quality metavariable", "#{quality = Meta(0)} Sort"),
        ("a quality parameter", "Sort"),
    ] {
        let verdicts = text_refusals(&fill!("let /held: ${sort} = #NatType;", sort));

        assert!(
            refuses(&verdicts, Some("held"), |error| matches!(
                error,
                Error::OpenSort(_)
            )),
            "the certifier accepted a module carrying {quality}: {verdicts:?}",
        );
    }
}

/// The control for the fixture above: the same type at a ground sort stays accepted, and so does a declaration into one.
#[test]
fn a_ground_level_in_the_same_positions_is_accepted() {
    let level = 0;
    let declared = LEVEL_AT
        .iter()
        .map(|(label, _, text)| (*label, fill!(text, context = "", level)));
    let closing = LEVEL_AT_THE_CLOSE
        .iter()
        .map(|(label, text)| (*label, fill!(text, level)));
    for (label, text) in declared.chain(closing) {
        assert_eq!(
            text_refusals(&text),
            Vec::new(),
            "{label}: the boundary pass refused a level that holds no residue",
        );
    }
}

/// A level naming a universe parameter its declaration does not have, in each position the boundary pass walks.
///
/// A declaration's universe scheme is a promise that every level it mentions is either ground or one of the parameters it declares, so a use site fully determines it. `universe_escape` checks that promise, beside `universe_residue`: where that one looks for an unsolved *metavariable* in a level, this one looks for a parameter index past the declaration's own count.
///
/// What makes that a soundness question rather than a tidiness one is what instantiation does next. `instantiate_universes` substitutes the indices an instance supplies and leaves any other as it stands, so an index past the scheme reaches the use site as the use site's own parameter of that index: a capture, a level of the reader's standing where the declaration meant one of its own, and the hierarchy's questions are then decided about the wrong one.
///
/// No module here is reachable from a surface program, a declaration's levels closing over the parameters it declares, so only these fixtures put the rule to the test.
///
/// The control is [`a_level_naming_a_declared_universe_parameter_is_accepted`], the same positions of a declaration with the parameter actually declared. It is not decoration: the prelude is universe-polymorphic throughout, so a check that refused every parameter-naming level would reject the standard library rather than this.
#[test]
fn a_level_naming_an_undeclared_universe_parameter_is_refused() {
    let level = "u";
    let declared = LEVEL_AT
        .iter()
        .map(|(label, refused, text)| (*label, Some(*refused), fill!(text, context = "", level)));
    let closing = LEVEL_AT_THE_CLOSE
        .iter()
        .map(|(label, text)| (*label, None, fill!(text, level)));
    for (label, refused, text) in declared.chain(closing) {
        let verdicts = text_refusals(&text);

        assert!(
            refuses(&verdicts, refused, |error| matches!(
                error,
                Error::UnclosedUniverses
            )),
            "{label}: the certifier accepted a level naming a parameter the declaration does not declare: {verdicts:?}",
        );
    }
}

/// The control for the fixture above: the same level in the same positions, with the declaration declaring the parameter it names, held below `Type 2` where the position is of one.
#[test]
fn a_level_naming_a_declared_universe_parameter_is_accepted() {
    let context = "#{universe_context = {parameter_count = 1, constraints = [u <= 1]}}";
    let level = "u";
    for (label, _, text) in LEVEL_AT {
        assert_eq!(
            text_refusals(&fill!(text, context, level)),
            Vec::new(),
            "{label}: the boundary pass refused a parameter the declaration declares",
        );
    }
}

/// A universe instance supplying fewer levels, or more, than the scheme it instantiates has parameters, at each node that states one.
///
/// `Certifier::check_instance` discharges a scheme's *constraints* at the levels an occurrence supplies, and that is all it does. A scheme with an empty constraint set therefore accepts an instance of any width — the loop body never runs — so the width needs a check of its own, which `check_instance` makes first, of a node as it is typed. An arm no value takes is typed by nothing, so an instance in it is counted by nothing, and no reduction takes it.
///
/// The consequence is the capture [`a_level_naming_an_undeclared_universe_parameter_is_refused`] records, reached from the other side. That fixture is about a declaration naming a parameter it does not have; this one is about a declaration naming a parameter it *does* have, at an occurrence that does not supply it. `instantiate_universes` leaves whatever the instance does not supply as it stands, so `Levelled`'s `Type.{param 1}` at the one-level instance `[param 0]` stays `Type.{param 1}` — and `param 1` at the use site is the *use site's* own second parameter, not the declaration's. A level the declaration meant is now one of the reader's, and cumulativity is decided about the wrong one.
///
/// Not reachable from a surface program, elaboration writing each occurrence at the instance it minted for it, so only this fixture puts the rule to the test.
///
/// The control is [`a_universe_instance_of_the_declared_width_is_accepted`], the same occurrences supplying both levels. It is load-bearing: every occurrence of a universe-polymorphic declaration in the prelude carries an instance, so a width check that got the bound wrong would reject the standard library rather than this.
#[test]
fn a_universe_instance_of_another_width_than_its_scheme_is_refused() {
    for (node, claimed, occurrence) in OCCURRENCES {
        for (levels, stated) in [("u", 1), ("u, u, u", 3)] {
            let verdicts = occurring_at((claimed, occurrence), levels);

            assert!(
                refuses(
                    &verdicts,
                    Some("held"),
                    miscounted(Counted::UniverseLevels, 2, stated)
                ),
                "{node}: the certifier read an occurrence at {stated} levels where its scheme declares two: {verdicts:?}",
            );
        }
    }
}

/// The control for the fixture above: the same occurrences, supplying one level per declared parameter.
#[test]
fn a_universe_instance_of_the_declared_width_is_accepted() {
    for (node, claimed, occurrence) in OCCURRENCES {
        assert_eq!(
            occurring_at((claimed, occurrence), "u, u"),
            Vec::new(),
            "{node}: refused at exactly the levels its scheme declares",
        );
    }
}

/// An instance at the top of the offset range, read through a scheme that adds to it, is refused as an overflow rather than wrapped or saturated.
///
/// A level is `max(constant, head + offset, …)` over `u32` offsets, and an occurrence's sort or type is its scheme's read at the levels it states, so a scheme's `u + 1` at `u = u32::MAX` asks for a successor no offset holds. Saturated, the successor would be its own level and `Type.{MAX} : Type.{MAX}` would be the collapse the hierarchy exists to refuse; wrapped, it would be `Type.{0}`, below what it types. Both are refused by `Level::checked_add` as `OffsetOverflow`, in a family's sort read at an instance and in a definition's type read at one. Reachable from no surface program, which spells no level.
///
/// The control is [`an_instance_below_the_top_of_the_offset_range_is_accepted`], the same two occurrences two below the top, where the definition's own type still has a sort.
#[test]
fn an_instance_at_the_top_of_the_offset_range_is_refused_as_an_overflow() {
    let (instance, claimed) = (TOP.to_string(), "Type".to_string());
    for (label, text) in [
        ("a family's sort", fill!(FAMILY_AT, instance, claimed)),
        ("a definition's type", fill!(LIFTED_AT, instance, claimed)),
    ] {
        let verdicts = text_refusals(&text);

        assert!(
            matches!(
                verdicts.as_slice(),
                [Refusal {
                    name: Some(name),
                    error: Error::Reduce(ReduceError::Universe(UniverseError::OffsetOverflow)),
                }] if *name == global("held")
            ),
            "{label}: the certifier read a successor past the top of the offset range: {verdicts:?}",
        );
    }
}

/// The control for the fixture above: the same occurrences two below the top, where every successor the walk takes has an offset to land on.
#[test]
fn an_instance_below_the_top_of_the_offset_range_is_accepted() {
    let instance = (TOP - 2).to_string();
    let claimed = fill!("#{level = ${level}} Type", level = TOP - 1);
    for (label, text) in [
        ("a family's sort", fill!(FAMILY_AT, instance, claimed)),
        ("a definition's type", fill!(LIFTED_AT, instance, claimed)),
    ] {
        assert_eq!(
            text_refusals(&text),
            Vec::new(),
            "{label}: the certifier refused an instance whose successors all fit",
        );
    }
}

/// An occurrence of a universe-polymorphic definition that states no instance is refused rather than typed at the scheme's own type, which would discharge nothing.
///
/// An occurrence stating no level of a universe scheme denotes none of its instances. `curios-elab` never builds one, writing every reference to a declaration at the instance it chooses, and the certifier neither unfolds one — `Certifier::value_at` withholds the body of an instance short of its scheme, as `curios-elab`'s `Frames::value_at` does, for the reason that one states: unfolding it "would leak the scheme's parameters" — nor types it, refusing its instance's arity: handing the stored type back whole would hand back the scheme's parameters with it.
///
/// Two things would follow from that, and the second is what this asserts. The scheme's parameters are *captured* — `A`'s `Type v` is read as the ambient item's `v`, so a level belonging to one scheme becomes a level the using item quantifies over, which is the collapse at the neighbouring position. And `check_instance` would never run, so the scheme's own constraints would be discharged by nothing. `A` here is well formed only where `u + 1 <= v`, and the second case below is that same occurrence with its instance stated, refused for exactly that reason — so the two cases differ in nothing but whether dropping the instance also drops the rule.
///
/// Reachable from no surface program, since the elaborator states every occurrence's instance before the certifier is asked, which is why this belongs here.
///
/// The control is [`an_occurrence_stating_its_universe_instance_is_still_accepted`], and it holds the two spellings the rule must keep: an instance that does discharge the constraint, and a bare occurrence of a *monomorphic* definition, which is how every definition with no universe parameters is written.
#[test]
fn a_bare_occurrence_of_a_universe_scheme_is_refused() {
    for (label, body, refusal) in [
        (
            "the bare occurrence",
            "/A",
            "universe levels: expected 2, found 0",
        ),
        (
            "the same occurrence with its instance stated",
            "#{universes = {levels = [u, v]}} /A",
            "does not satisfy its scheme",
        ),
    ] {
        let verdicts = text_refusals(&fill!(
            "${SCHEME}\n#{universe_context = {parameter_count = 2}}\nlet /user: #{level = v} Type =\n    ${body};",
            SCHEME,
            body
        ));

        assert!(
            refuses(&verdicts, Some("user"), |error| error
                .rendered(&Spelling::new(&SYNTAX))
                .contains(refusal)),
            "{label}: the certifier read a universe scheme at the ambient item's parameters: {verdicts:?}",
        );
    }
}

/// The control: an occurrence that *states* its instance stays accepted, and so does a bare occurrence of a monomorphic definition.
///
/// The first half is what stops the witness above being closed by over-refusal — a rule refusing every occurrence of a universe scheme would pass it and take universe polymorphism with it. The second half is the larger one, and it is why the rule reads the scheme's *width* rather than the occurrence's shape: an occurrence at no levels is how every definition with no universe parameters is written, so refusing bare occurrences as a class would refuse the standard library rather than this fixture. The scheme is also checked standing alone, since `A` must remain well formed for the witness's refusals to be about its use.
#[test]
fn an_occurrence_stating_its_universe_instance_is_still_accepted() {
    assert_eq!(
        text_refusals(SCHEME),
        Vec::new(),
        "the universe scheme was refused standing alone",
    );
    assert_eq!(
        text_refusals(&fill!(
            "${SCHEME}\n#{universe_context = {parameter_count = 2, constraints = [u + 1 <= v]}}\nlet /user: #{level = v} Type =\n    #{universes = {levels = [u, v]}} /A;",
            SCHEME
        )),
        Vec::new(),
        "an occurrence discharging its scheme's constraint was refused",
    );
    assert_eq!(
        text_refusals("let /zero: #NatType = 0;\nlet /echo: #NatType = /zero;"),
        Vec::new(),
        "a bare occurrence of a monomorphic definition was refused",
    );
}

/// An arm's case equation does not refine an occurrence that merely *projects* onto its scrutinee, which would certify a coercion between two types the certifier itself calls distinct.
///
/// A store keying both sides with their universes left out, every `Type` payload at one ground level, would read that key as a quotient by definitional equality, and it is not one: `Type 0` and `Type 1` are distinct terms, and the whole universe hierarchy is the claim that they are not interchangeable. Scrutinizing `f<0>(x)` would record the equation under the key `f(x)`, and the *unrelated* stuck term `f<1>(x)` would probe to that same key and be refined to the arm's `wrap(T)` — a case value it was never shown to have.
///
/// Level 1 is what makes the two indices genuinely different rather than merely differently spelled: `f`'s body carries its parameter into a constructor payload, so `f<0>(x)` and `f<1>(x)` reduce to `wrap(Type 0)` and `wrap(Type 1)`. The row with no arm open below is that fact stated as an assertion — the certifier refuses the very same coercion — so the arm is the whole of what admitted it. The premise "a universe argument cannot affect computation" is false: Core has no eliminator *over* levels, but `Type u` embeds one in a term, and a payload position is where it becomes a value difference.
///
/// It is a constructed module and never a `.crs`: the elaborator mints its own levels, so no surface program spells the two instances this pair needs.
///
/// The control is [`a_case_equation_still_refines_the_occurrence_it_scrutinized`], and it is what proves the rule is not shut by disabling refinement outright.
#[test]
fn a_case_equation_does_not_refine_an_occurrence_at_another_universe_instance() {
    let (at_zero, at_one) = (
        "#{node = InductType} /Q()((#{universes = {levels = [0]}} /f)(x))",
        "#{node = InductType} /Q()((#{universes = {levels = [1]}} /f)(x))",
    );
    for (label, body) in [
        (
            "through the arm",
            fill!(
                "#{goal = ${at_one}, cases = {family = /E}}\n        match (#{universes = {levels = [0]}} /f)(x)\n        | wrap(T) => q\n        end",
                at_one
            ),
        ),
        ("with no arm open", "q".to_string()),
    ] {
        let verdicts = text_certified_within(
            &fill!(
                "${WRAPPED}\nlet /coerce: (x: #NatType, q: ${at_zero}) -> ${at_one} =\n    (x: #NatType, q: ${at_zero}) =>\n        ${body};",
                WRAPPED,
                at_zero,
                at_one,
                body
            ),
            10_000_000,
        )
        .into_refusals();

        assert!(
            refuses(&verdicts, Some("coerce"), |error| matches!(
                error,
                Error::Mismatch { .. }
            )),
            "{label}: a case equation refined an occurrence at another universe instance: {verdicts:?}",
        );
    }
}

/// The control: an equation still refines the occurrence the arm actually scrutinized.
///
/// A goal over the scrutinee is the shape where the equation is load-bearing rather than incidental — the arm body is `q : Q(f<0>(x))` and the goal puts it at `Q(wrap(T))`, and nothing but `f<0>(x) ≡ wrap(T)` bridges those. So a key strict enough to refuse the witness above and *also* strict enough to miss its own scrutinee would fail here, which is the brick this fixture exists to catch: the convoy pattern is what the store is for, and refusing everything would take it with the fix.
#[test]
fn a_case_equation_still_refines_the_occurrence_it_scrutinized() {
    let at_zero = "#{node = InductType} /Q()((#{universes = {levels = [0]}} /f)(x))";

    assert_eq!(
        text_certified_within(
            &fill!(
                "${WRAPPED}\nlet /coerce: (x: #NatType, q: ${at_zero}) -> ${at_zero} =\n    (x: #NatType, q: ${at_zero}) =>\n        #{goal = ${at_zero}, cases = {family = /E}} match (#{universes = {levels = [0]}} /f)(x) | wrap(T) => q end;",
                WRAPPED,
                at_zero
            ),
            10_000_000,
        )
        .refusals(),
        Vec::new(),
        "a case equation stopped refining the occurrence it scrutinized",
    );
}

/// A definition whose declared type is a member of a recursion is read at the levels its own instance states.
///
/// `carrier@{p} : stated@{p} = Type p`, where `stated@{p}` is `Type (p + 1)`: a reader stating `carrier@{5}` is owed that type at `p := 5`, which forces `Type 6`. Claiming it at `Type 1` is a mismatch.
///
/// This is site one of the four `xboard/archive/formation/2026_11_02_a_group_met_as_a_bare_projection_is_checked_under_the_enclosing_declarations_constraints_and_read_under_the_readers/` was admitted through. While a group stood in a term and bound universe parameters of its own, an instance of the declaration substituted nothing in it, and the type reduced under the reader's own `p` — `p ≤ 0`, stated below — so `Type 1` was admitted with no verdict. What stands is the refusal, with the honest claim as its control.
#[test]
fn a_declared_type_that_is_a_recursions_member_is_read_at_its_instances_levels() {
    let module = |claimed: &str| {
        text_refusals(&fill!(
            r#"
#{rec = /stated, universe_context = {parameter_count = 1}}
let /stated: #{level = u + 2} Type = #{level = u + 1} Type;
#{universe_context = {parameter_count = 1}}
let /carrier:
    #{universes = {levels = [u]}} /stated =
    #{level = u} Type;

#{universe_context = {parameter_count = 1, constraints = [u <= 0]}}
let /reads: #{level = ${claimed}} Type =
    #{universes = {levels = [5]}} /carrier;
"#,
            claimed
        ))
    };

    let verdicts = module("1");
    assert!(
        reads_mismatched(&verdicts),
        "a declared type was read at the reader's levels: {verdicts:?}"
    );
    assert_eq!(
        module("6"),
        Vec::new(),
        "the same reader claiming the level the instance states was refused",
    );
}

/// The type of a recursion's member is read at the levels the occurrence's instance states.
///
/// `carrier@{p} : Type (p + 1) = Type p`, a recursion of one, with an occurrence stating `carrier@{5}` is owed `Type 6`, so claiming it at `Type 1` is a mismatch.
///
/// This is the certifier's half of site two of `xboard/archive/formation/2026_11_02_a_group_met_as_a_bare_projection_is_checked_under_the_enclosing_declarations_constraints_and_read_under_the_readers/`, and unlike the three fixtures beside it this one tells nothing apart: the cause at this site was the elaborator's, which handed an occurrence a member's type with the group's binder still over it. It holds the certifier's reading still.
#[test]
fn an_exported_member_type_is_read_at_the_occurrences_instance() {
    let module = |claimed: &str| {
        text_refusals(&fill!(
            r#"
#{rec = /carrier, universe_context = {parameter_count = 1}}
let /carrier: #{level = u + 1} Type =
    #{level = u} Type;

#{universe_context = {parameter_count = 1, constraints = [u <= 0]}}
let /reads: #{level = ${claimed}} Type =
    #{universes = {levels = [5]}} /carrier;
"#,
            claimed
        ))
    };

    let verdicts = module("1");
    assert!(
        reads_mismatched(&verdicts),
        "a member's type was read at the reader's levels: {verdicts:?}"
    );
    assert_eq!(
        module("6"),
        Vec::new(),
        "the same occurrence claiming the level its instance states was refused",
    );
}

/// A definition's stored body is read at the levels its own instance states, the recursion it names included.
///
/// `carrier@{p} : Type (p + 2) = stated@{p}` stores a call of the recursion as its *value*. A reader whose declared type is `carrier@{5}` forces that value and is owed `Type 6`, so its body must be a type below level six: `Type 5` inhabits it and `Type 6` does not.
///
/// This is site four. While the group bound levels of its own, this body reduced to `Type (p + 1)` at the reader's `p ≤ 0` — `Type 1` — so `Type 0` inhabited it and `Type 5` did not: both of the assertions below stood the other way round.
#[test]
fn a_stored_body_is_forced_at_its_instances_levels() {
    let type_ = "#{universes = {levels = [5]}} /carrier";
    let module = |value: &str| text_refusals(&fill!(STORED, declared = type_, value));

    let verdicts = module("#{level = 6} Type");
    assert!(
        reads_mismatched(&verdicts),
        "a stored body was forced at the reader's levels: {verdicts:?}"
    );
    assert_eq!(
        module("#{level = 5} Type"),
        Vec::new(),
        "the inhabitant the instance's levels admit was refused",
    );
}

/// The value sort the walk states of a definition is the sort its value has at its own instance's levels, so the shadowed reading cannot be laundered into a believed fact.
///
/// The walk states a definition's value sort as `sort_of` of its value, and `sort_of`'s `published` arm then hands that stated sort to every later reader with nothing run and no `check_instance`. That is what makes this position worse than the four sites it stands beside: each of those is a lie a reader has to reach for, while this one becomes a fact recorded on the definition.
///
/// `carrier@{p} : Type (p + 2) = let w : Nat = 0 in stated@{p}` has the value `Type 6` at `p := 5`, whose sort is `Type 7`. While a group bound its own levels the value reduced to `Type (q + 1)` under the reader's `q ≤ 0` — `Type 1` — and `Type 2` was the sort that reading reached. What the module says of the sort is read by nothing.
///
/// Beside this, `Judge::sort_below` through `curios-analysis`'s `fits_its_variable` is the cause's other consumer of a level, which a hand-written indexed family, match and inversion would reach; a `False` through it is another witness of the same ticket rather than a second one, and no fixture is built for it here.
#[test]
fn a_published_value_sort_is_the_sort_its_instance_reaches() {
    for said in [2, 7] {
        let rechecked = text_certified(&fill!(
            r#"
#{rec = /stated, universe_context = {parameter_count = 1}}
let /stated: #{level = u + 2} Type = #{level = u + 1} Type;
#{universe_context = {parameter_count = 1}}
let /carrier: #{level = u + 2} Type =
    let w: #NatType = 0;
    #{universes = {levels = [u]}} /stated;

#{universe_context = {parameter_count = 1, constraints = [u <= 0]}, value_sort = #{level = ${said}} Type}
let /published: #{level = 7} Type =
    #{universes = {levels = [5]}} /carrier;
"#,
            said
        ));

        assert_eq!(rechecked.refusals(), Vec::new(), "{said:?}");
        let Item::Let(definition) = &rechecked.definitions().items[2] else {
            panic!("`published` is the module's third item");
        };
        assert_eq!(definition.name, global("published"));
        assert_eq!(
            definition.value_sort.clone().map(curios_core::Sort::term),
            Some(term("#{level = 7} Type")),
            "{said:?}",
        );
    }
}

/// A registry entry's field type is read at the levels the occurrence's instance states.
///
/// `struct R@{p} : Type (p + 2) { f : stated@{p} }`, where `stated@{p}` is `Type (p + 1)`, has its field typed once, positionally, under the declaration's own constraints (`check_signature`), and `infer`'s projection rule then reads that field type at the occurrence's instance: `R.{5}{Type 0}.f` is owed `Type 6`, so claiming it at `Type 1` is a mismatch.
///
/// This is site three, and by the same code path it stands for the entry's arity, its result sort, its parameter telescope, its constructor telescopes and its index targets, each of which `check_signature` types the same way. The field's value is `Type 0`, which inhabits the field type under either reading, so the reader's claim is all that moves: while the group bound its own levels the field type arrived as `Type (q + 1)` under the reader's `q ≤ 0`, and `Type 1` was what the projection answered.
#[test]
fn a_registry_field_type_is_read_at_the_occurrences_instance() {
    let module = |claimed: &str| {
        text_refusals(&fill!(
            r#"
#{rec = /stated, universe_context = {parameter_count = 1}}
let /stated: #{level = u + 2} Type = #{level = u + 1} Type;
#{universe_context = {parameter_count = 1}}
struct /R: pub #{level = u + 2} Type {
    f:
        #{universes = {levels = [u]}} /stated,
}

#{universe_context = {parameter_count = 1, constraints = [u <= 0]}}
let /reads: #{level = ${claimed}} Type =
    #{field = Struct(/R, 0)} (#{universes = {levels = [5]}} /R { Type }).0;
"#,
            claimed
        ))
    };

    let verdicts = module("1");
    assert!(
        reads_mismatched(&verdicts),
        "a field's type was read at the reader's levels: {verdicts:?}"
    );
    assert_eq!(
        module("6"),
        Vec::new(),
        "the field type at the occurrence's instance was refused",
    );
}

/// A recursion's member names only the universe parameters its declaration binds.
///
/// A level `param k` inside a member is the declaration's `k`th wherever it stands, and an instance of the declaration substitutes it with every other level it binds. The fixtures beside this one hold the four sites a *reader* reaches, of `xboard/archive/formation/2026_11_02_a_group_met_as_a_bare_projection_is_checked_under_the_enclosing_declarations_constraints_and_read_under_the_readers/`, and this one holds the boundary, which is what makes those four the only readings there are.
///
/// While a group bound parameters of its own, `param 1` inside a member of a one-parameter item was that item's own level, shifted past the group's binder — so the module below is the pre-collapse spelling of a legitimate group, and nothing about it is ill-formed on its face. The instance `held@{5}` states one level for a one-parameter scheme, so `Certifier::check_instance` passes on width and has no constraint to discharge; `instantiate_universes` then substitutes `param 0` and leaves `param 1` as it stands, and `param 1` at the reader is the *reader's* second parameter. Under the reader's own `param 1 ≤ 0` the member's body reads as `Type 1`, which the reader's `Type 0` inhabits. `universe_escape` is the whole of what refuses it, reaching a member through the opened view [`RecItem::definitions`](curios_core::RecItem::definitions) hands back, at the item's own count.
///
/// Reachable from no surface program, a group's levels closing over the parameters its declaration binds, so only this fixture puts the rule at this position.
///
/// The control is the same group with the item declaring the parameter its member names, read at an instance that states both.
#[test]
fn a_group_members_level_names_only_its_items_universe_parameters() {
    // The reader pins its own second parameter at zero: the level a captured `param 1` would be read at, and the one the member's own instance must answer instead.
    let module = |parameters: usize, instance: &str, claimed: &str| {
        text_refusals(&fill!(
            r#"
#{rec = /held, universe_context = {parameter_count = ${parameters}}}
let /held: #{level = v + 2} Type =
    #{level = v + 1} Type;

#{universe_context = {parameter_count = 2, constraints = [v <= 0]}}
let /reads: #{universes = {levels = [${instance}]}} /held =
    ${claimed};
"#,
            parameters,
            instance,
            claimed
        ))
    };

    let verdicts = module(1, "5", "Type");
    assert!(
        refuses(&verdicts, Some("held"), |error| matches!(
            error,
            Error::UnclosedUniverses
        )),
        "the certifier accepted a group member naming a level its item does not bind: {verdicts:?}",
    );
    assert_eq!(
        module(2, "5, 6", "#{level = 6} Type"),
        Vec::new(),
        "a member naming its item's own second parameter was refused",
    );
}

/// A universe context whose offsets sit at the top of the range is decided rather than saturated.
///
/// The soundness board states that level arithmetic is checked throughout and refuses with `OffsetOverflow`, "so the hierarchy cannot be collapsed by saturating it". `Level::checked_add` is one half of that, and [`an_instance_at_the_top_of_the_offset_range_is_refused_as_an_overflow`] holds it. The other half is the arithmetic the two level *decisions* run: `LevelModel::raise` adds a clause's shift to an offset and `ceiling` multiplies a gain by a head count, both saturating, and `satisfiable` and `entails` read the result. Saturated into agreement, a loop would answer *satisfiable* — a pass raising nothing is the least model — and the walk would assume a hypothesis set from which `entails` proves every level relation and `check_instance` discharges nothing (`curios-cert/src/satisfy.rs`).
///
/// Two readings are put here, the two the decisions are. `param 0 + u32::MAX ≤ param 0` is a loop whose every pass climbs by the largest offset a level holds, so the floor passes the ceiling rather than settling: refused as unsatisfiable. And under the satisfiable `param 0 + (u32::MAX - 1) ≤ param 1`, the bound `Type (param 0 + u32::MAX - 1) : Type (param 1)` asks `param 0 + u32::MAX ≤ param 1`, one rung above what the hypothesis states: the derivation must stop one short of it instead of saturating onto it.
///
/// The controls are the two sets with the same offsets the other way round, where the hypothesis does state the bound: both must stand, since a decision that refused every large offset would shut this with a brick.
#[test]
fn a_universe_context_at_the_top_of_the_offset_range_is_decided_rather_than_saturated() {
    let (top, below) = (TOP, TOP - 1);
    let module = |parameters: usize, constraint: &str, type_: &str, value: &str| {
        text_refusals(&fill!(
            "#{universe_context = {parameter_count = ${parameters}, constraints = [${constraint}]}}\nlet /held: ${declared} =\n    ${value};",
            parameters,
            constraint,
            declared = type_,
            value
        ))
    };
    let raised = fill!("#{level = u + ${below}} Type", below);

    let verdicts = module(1, &fill!("u + ${top} <= u", top), "#NatType", "0");
    assert!(
        refuses(&verdicts, Some("held"), |error| matches!(
            error,
            Error::UnsatisfiableUniverses
        )),
        "a loop through the largest offset a level holds was called satisfiable: {verdicts:?}",
    );

    let verdicts = module(
        2,
        &fill!("u + ${below} <= v", below),
        "#{level = v} Type",
        &raised,
    );
    assert!(
        refuses(&verdicts, Some("held"), |error| matches!(
            error,
            Error::Mismatch { .. }
        )),
        "a bound one rung above the hypothesis was derived at the top of the offset range: {verdicts:?}",
    );

    assert_eq!(
        module(1, &fill!("u <= u + ${top}", top), "#NatType", "0"),
        Vec::new(),
        "a set with a model at every assignment was refused for its offsets",
    );
    assert_eq!(
        module(
            2,
            &fill!("u + ${top} <= v", top),
            "#{level = v} Type",
            &raised
        ),
        Vec::new(),
        "a bound the hypothesis states at the top of the offset range was not derived",
    );
}

/// `Type u` and `Type v` are one under `same`'s constraints, `u <= v` and `v <= u`, and `same` files that verdict, over two terms naming no local, for the rest of its declaration; `cast` states the same two levels under no constraint, where they are apart, and its comparison is keyed by the same terms.
const A_VERDICT_UNDER_ANOTHER_DECLARATIONS_CONSTRAINTS: &str = r#"
#{universe_context = {parameter_count = 2, constraints = [u <= v, v <= u]}}
let /same : (
    f: (
        X:
            #{level = u}
            Type
    ) -> X
) -> (
    X:
        #{level = v}
        Type
) -> X =
    (
        f: (
            X:
                #{level = u}
                Type
        ) -> X
    ) =>
        f;
#{universe_context = {parameter_count = 2}}
let /cast : (
    f: (
        X:
            #{level = u}
            Type
    ) -> X
) -> (
    X:
        #{level = v}
        Type
) -> X =
    (
        f: (
            X:
                #{level = u}
                Type
        ) -> X
    ) =>
        f;
/std/Bool/False
"#;

// Every table is cleared where the budget is restored, and `cast`'s judgment restores it, so its comparison of the two levels is asked again under its own constraints and refused; the closing term, a proposition and no proof of one, is refused where it stands.
#[test]
fn a_verdict_under_one_declarations_constraints_is_no_answer_under_anothers() {
    let verdicts = core_text_refusals(&fill!(
        "${PROPOSITIONS}\n${A_VERDICT_UNDER_ANOTHER_DECLARATIONS_CONSTRAINTS}",
        PROPOSITIONS,
        A_VERDICT_UNDER_ANOTHER_DECLARATIONS_CONSTRAINTS
    ));

    assert!(
        matches!(
            &verdicts[..],
            [
                Refusal { name: Some(cast), error: Error::Mismatch { .. } },
                Refusal { name: None, error: Error::Mismatch { .. } },
            ] if *cast == global("cast")
        ),
        "{verdicts:?}"
    );
}

/// `Nested@{u}` stores a recursion whose body names another, and `Goal@{u}` one a match's goal names; forced, each is `Type (u + 1)`. Each reader pins its own level at zero, the level a reading under its constraints would hand the recursion, and states `{5}`.
const RECURSIONS_IN_A_RECURSION_AND_A_GOAL: &str = r#"
#{rec = /inner, universe_context = {parameter_count = 1}}
let /inner: #{level = u + 2} Type =
    #{level = u + 1}
    Type;
#{rec = /outer, universe_context = {parameter_count = 1}}
let /outer: #{level = u + 2} Type = #{universes = {levels = [u]}} /inner;
#{universe_context = {parameter_count = 1}}
let /Nested : #{level = u + 2} Type =
    #{universes = {levels = [u]}} /outer;
#{rec = /goal, universe_context = {parameter_count = 1}}
let /goal: #{level = u + 2} Type =
    #{level = u + 1}
    Type;
#{universe_context = {parameter_count = 1}}
let /Goal : #{level = u + 2} Type =
    #{universes = {levels = [u]}} /goal;
#{universe_context = {parameter_count = 1, constraints = [u <= 0]}}
let /nestedHonest : #{universes = {levels = [5]}} /Nested = #{level = 5} Type;
#{universe_context = {parameter_count = 1, constraints = [u <= 0]}}
let /nestedLowered : #{universes = {levels = [5]}} /Nested = #{level = 6} Type;
#{universe_context = {parameter_count = 1, constraints = [u <= 0]}}
let /goalHonest : (n: #NatType) -> #{level = 6} Type =
    (n: #NatType) =>
        #{goal = #{universes = {levels = [5]}} /Goal}
        match n
        | 0 =>
            #{level = 5}
            Type
        | k + 1 =>
            #{level = 5}
            Type
        end;
#{universe_context = {parameter_count = 1, constraints = [u <= 0]}}
let /goalLowered : (n: #NatType) -> #{level = 7} Type =
    (n: #NatType) =>
        #{goal = #{universes = {levels = [5]}} /Goal}
        match n
        | 0 =>
            #{level = 6}
            Type
        | k + 1 =>
            #{level = 6}
            Type
        end;
/std/Bool/False
"#;

/// A recursion named inside a recursion, and one a goal names, are read at the levels the instance of the declaration holding them states, as the four sites [`a_declared_type_that_is_a_recursions_member_is_read_at_its_instances_levels`] and its neighbours hold read a recursion named alone: `Type 5` inhabits `Nested@{5}` and an arm of `Type 5` stands at `Goal@{5}`, where `Type 6` does neither, whatever the reader's own level is held to.
#[test]
fn a_recursion_named_by_a_recursion_or_by_a_goal_is_read_at_its_instances_levels() {
    let verdicts = core_text_refusals(&fill!(
        "${PROPOSITIONS}\n${RECURSIONS_IN_A_RECURSION_AND_A_GOAL}",
        PROPOSITIONS,
        RECURSIONS_IN_A_RECURSION_AND_A_GOAL
    ));

    for symbol in ["nestedLowered", "goalLowered"] {
        assert!(
            verdicts
                .iter()
                .any(|verdict| verdict.name == Some(global(symbol))
                    && matches!(verdict.error, Error::Mismatch { .. })),
            "{symbol}: {verdicts:?}"
        );
    }
    for symbol in ["Nested", "Goal", "nestedHonest", "goalHonest"] {
        assert!(
            verdicts
                .iter()
                .all(|verdict| verdict.name != Some(global(symbol))),
            "{symbol}: {verdicts:?}"
        );
    }
}

/// A group of two members, `/a` and `/b`, whose `/b` names its sibling by its declaration at level 0 where the group stands at `u`: the reader keeps an instance of a member at another instance as the global, so `b`'s arm calls `/a.{0}`, a group member called below its declaration's level, which no group binds a universe to state.
const A_MEMBER_NAMED_AT_ANOTHER_INSTANCE: &str = r#"
#{rec = /a, universe_context = {parameter_count = 1}}
let /a: (k: #NatType) -> #{level = u + 1} Type =
    (k: #NatType) =>
        #{goal = #{level = u + 1} Type}
        match k
        | 0 => #NatType
        | s + 1 => (#{universes = {levels = [u]}} /b)(s)
        end;
#{rec = /a, universe_context = {parameter_count = 1}}
let /b: (k: #NatType) -> #{level = u + 1} Type =
    (k: #NatType) =>
        #{goal = #{level = u + 1} Type}
        match k
        | 0 => #{level = u} Type
        | s + 1 => (#{universes = {levels = [0]}} /a)(s)
        end;
/std/Bool/True/qed()
"#;

// A member's levels are its declaration's: naming a sibling by its declaration at another instance is a call of a name the group is still defining, so the group is refused for it, though the calls it does make of itself descend.
#[test]
fn a_member_naming_its_siblings_declaration_at_another_instance_is_refused() {
    let verdicts = core_text_refusals(&fill!(
        "${PROPOSITIONS}\n${A_MEMBER_NAMED_AT_ANOTHER_INSTANCE}",
        PROPOSITIONS,
        A_MEMBER_NAMED_AT_ANOTHER_INSTANCE
    ));

    assert!(
        refuses(&verdicts, Some("a"), |error| *error
            == Error::Undeclared(global("a"))),
        "{verdicts:?}"
    );
}

/// `held.{u, v | ${constraint}} : Type (u + 1) = Type v`, which asks `v + 1 ≤ u + 1`.
const A_TYPE_UNDER_A_BOUND_STATED_HIGHER: &str = r#"
#{universe_context = {parameter_count = 2, constraints = [${constraint}]}}
let /held: #{level = u + 1} Type =
    #{level = v} Type;
"#;

// A constraint is assumed for what it states over the naturals, whoever wrote it: `v + 2 ≤ u + 2` is `v ≤ u`, and under either `Type v` stands at `Type (u + 1)`, which asks `v + 1 ≤ u + 1`. The elaborator cancels the offset two sides share before it files a constraint, so the first spelling is Curios/Core's alone. Under the opposite bound the definition is refused, as under none.
#[test]
fn a_bound_stated_some_levels_up_is_assumed_for_what_it_states() {
    let verdicts =
        |constraint: &str| text_refusals(&fill!(A_TYPE_UNDER_A_BOUND_STATED_HIGHER, constraint));

    for constraint in ["v + 2 <= u + 2", "v <= u"] {
        assert!(verdicts(constraint).is_empty(), "`{constraint}`");
    }
    for constraint in ["u + 2 <= v + 2", "u <= v"] {
        let refused = verdicts(constraint);

        assert!(
            refused.len() == 1
                && refuses(&refused, Some("held"), |error| matches!(
                    error,
                    Error::Mismatch { .. }
                )),
            "`{constraint}`: {refused:?}"
        );
    }
}
