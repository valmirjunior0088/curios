//! The contexts: one for each child a term former holds, so that every seed is stated under every position conversion compares a child at.
//!
//! A context is a term with a hole. Conversion is a congruence, so a seed that holds, holds under each of them, and each of them keeps its hole — nothing here discards what fills it — so a near miss stays one. A row under a context states no side of its own: its side is its seed's, and a checker that puts it on the other is listed in the table of parted rows.
//!
//! **Where a hole lands is read back.** A context names the former its hole sits directly under, and `every_context_places_its_hole_under_the_former_it_names` reads that off the term the elaborator builds for it around a marker. [`former`] names a former by a `match` over `Subterm` with no wildcard, and over `Cases` beneath it, so a former added to Core does not compile here until it says whether a context holds a hole under it. What the lint holds is the former and the kind of elimination; which of a former's children a context's hole is, is the context's to state.

use {
    super::*,
    curios_common::{Qualifier, recurse},
    curios_core::{Bound, Carrier, Cases, Global, Item, Match, Subterm, Term, Universes, Visit},
    curios_elab::DEFAULT_BUDGET,
    curios_module::RootSource,
    curios_surface::Entrypoint,
};

/// The former a hole sits directly under, in the term the elaborator builds.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum Former {
    Apply,
    Func,
    FuncType,
    Tuple,
    TupleType,
    InductType,
    StructType,
    Struct,
    Proj,
    Let,
    Intrinsic,
    BoolMatch,
    NatMatch,
    LiteralMatch,
    ListMatch,
    FamilyMatch,
}

/// The former `parent` is, where a context holds a hole under it, named with no wildcard so that a former added to Core is placed here before this compiles.
fn former(parent: &Subterm) -> Option<Former> {
    match parent {
        Subterm::Apply(_) => Some(Former::Apply),
        Subterm::Func(_) => Some(Former::Func),
        Subterm::FuncType(_) => Some(Former::FuncType),
        Subterm::Tuple(_) => Some(Former::Tuple),
        Subterm::TupleType(_) => Some(Former::TupleType),
        Subterm::InductType(_) => Some(Former::InductType),
        Subterm::StructType(_) => Some(Former::StructType),
        Subterm::Struct(_) => Some(Former::Struct),
        Subterm::Proj(_) => Some(Former::Proj),
        Subterm::Let(_) => Some(Former::Let),
        Subterm::Intrinsic(_) => Some(Former::Intrinsic),
        Subterm::Match(Match { cases, .. }) => match cases {
            Cases::Bool { .. } => Some(Former::BoolMatch),
            Cases::Switch { .. } => Some(Former::LiteralMatch),
            Cases::Induct { .. } => Some(Former::FamilyMatch),
            Cases::FreeMonoid { carrier } => match carrier {
                Carrier::Nat { .. } => Some(Former::NatMatch),
                Carrier::List { .. } => Some(Former::ListMatch),
                // A packed word's fold. No seed is a word, and the words' own laws are the grid's rows.
                Carrier::Bytes { .. } => None,
            },
        },
        // Written as a call of its constructor, which reduction rebuilds as this node: the contexts under an application are the ones that reach it.
        Subterm::Variant(_) => None,
        // A local recursive group and a host call: `tests::recursion` and `tests::host` hold what conversion makes of them.
        Subterm::Rec(_) | Subterm::Foreign(_) => None,
        // No term beneath it.
        Subterm::Sort(_) | Subterm::Var(_) | Subterm::Instance(_) => None,
        // No part of a finished term.
        Subterm::Metavar(_) | Subterm::Transient(_) => None,
    }
}

/// A term with a hole, as source: `{T}` stands for the type of what fills the hole, `{hole}` for what fills it, and `{rest}` for another inhabitant of that type, the same on both sides of a row.
struct Context {
    name: &'static str,
    under: Former,
    /// The binders it adds to a seed's.
    binders: &'static str,
    /// The type of the term around the hole.
    type_: &'static str,
    around: &'static str,
    /// The seed types its hole takes: every type, where empty.
    only: &'static [&'static str],
}

const fn any(
    name: &'static str,
    under: Former,
    binders: &'static str,
    type_: &'static str,
    around: &'static str,
) -> Context {
    at(&[], name, under, binders, type_, around)
}

const fn at(
    only: &'static [&'static str],
    name: &'static str,
    under: Former,
    binders: &'static str,
    type_: &'static str,
    around: &'static str,
) -> Context {
    Context {
        name,
        under,
        binders,
        type_,
        around,
        only,
    }
}

const FUNCTION: &[&str] = &["(Nat) -> Nat"];
const RECORD: &[&str] = &["{Nat, Nat}"];
const NUMBER: &[&str] = &["Nat"];
const TYPE: &[&str] = &["Type"];

/// A hole where each checker has the type to compare it at: an argument, a payload, a field, a component, an element, a body.
const TYPED: &[Context] = &[
    any(
        "a variable's argument",
        Former::Apply,
        "on: ({T}) -> Nat",
        "Nat",
        "on({hole})",
    ),
    any(
        "a definition's argument",
        Former::Apply,
        "count: Nat",
        "{T}",
        "hold({hole}, count)",
    ),
    any(
        "a recursive call's argument",
        Former::Apply,
        "count: Nat",
        "{T}",
        "carry(count, {hole})",
    ),
    any(
        "a constructor's payload",
        Former::Apply,
        "",
        "Option({T})",
        "Option/some({hole})",
    ),
    any(
        "a struct's field",
        Former::Struct,
        "",
        "Box({T})",
        "Box({T}) { held = {hole} }",
    ),
    any(
        "a tuple's component",
        Former::Tuple,
        "",
        "{{T}, Nat}",
        "({hole}, 0)",
    ),
    any(
        "a list's element",
        Former::Intrinsic,
        "",
        "List({T})",
        "[{hole}]",
    ),
    any(
        "a lambda's body",
        Former::Func,
        "",
        "(Nat) -> {T}",
        "(z: Nat) => {hole}",
    ),
    any(
        "a let's value",
        Former::Let,
        "",
        "{T}",
        "(() => let z = {hole}; z)()",
    ),
];

/// A hole in an arm of a stuck elimination, which the certifier compares at `Type`.
const ARMS: &[Context] = &[
    any(
        "an arm of a Bool match",
        Former::BoolMatch,
        "flag: Bool",
        "{T}",
        "match flag | true => {hole} | false => {rest} end",
    ),
    any(
        "the zero arm of a Nat match",
        Former::NatMatch,
        "count: Nat",
        "{T}",
        "match count | 0 => {hole} | pred + 1 => {rest} end",
    ),
    any(
        "the successor arm of a Nat match",
        Former::NatMatch,
        "count: Nat",
        "{T}",
        "match count | 0 => {rest} | pred + 1 => {hole} end",
    ),
    any(
        "an arm of a literal match",
        Former::LiteralMatch,
        "count: Nat",
        "{T}",
        "match count | 3 => {hole} | _ => {rest} end",
    ),
    any(
        "the default of a literal match",
        Former::LiteralMatch,
        "count: Nat",
        "{T}",
        "match count | 3 => {rest} | _ => {hole} end",
    ),
    any(
        "the empty arm of a List match",
        Former::ListMatch,
        "items: List(Nat)",
        "{T}",
        "match items | [] => {hole} | [head, ..tail] => {rest} end",
    ),
    any(
        "the cons arm of a List match",
        Former::ListMatch,
        "items: List(Nat)",
        "{T}",
        "match items | [] => {rest} | [head, ..tail] => {hole} end",
    ),
    any(
        "an arm of a family's match",
        Former::FamilyMatch,
        "maybe: Option(Nat)",
        "{T}",
        "match maybe | some(got) => {hole} | none() => {rest} end",
    ),
    any(
        "the default of a family's match",
        Former::FamilyMatch,
        "maybe: Option(Nat)",
        "{T}",
        "match maybe | some(got) => {rest} | _ => {hole} end",
    ),
    // The match's type computes on its scrutinee, so no reduction decides it and two such matches are compared arm by arm, each arm at no type its position hands: a seed is decided where only a lookup types it. The arm refines the scrutinee to a constructor over its own binder, which no seed writes, so the arm's type is the hole's alone.
    any(
        "an arm of a family's match at a type it computes",
        Former::FamilyMatch,
        "maybe: Option(Nat)",
        "Sel({T}, maybe)",
        "match maybe | some(got) => {hole} | none() => 0 end",
    ),
    // A match at a type with one inhabitant is decided by that type, whatever its arms hold. Beside a number it is not, and the number's projection compares the two matches arm by arm, so a component of an arm's tuple is where a seed at such a type is compared at no type.
    any(
        "a component of an arm's tuple",
        Former::Tuple,
        "flag: Bool",
        "{{T}, Nat}",
        "match flag | true => ({hole}, 1) | false => ({rest}, 2) end",
    ),
];

/// A hole that is what its former takes apart or computes on: a head, a scrutinee, an operand.
const HEADS: &[Context] = &[
    at(
        RECORD,
        "a projection's head",
        Former::Proj,
        "",
        "Nat",
        "({hole}).0",
    ),
    at(
        FUNCTION,
        "an application's head",
        Former::Apply,
        "",
        "Nat",
        "({hole})(7)",
    ),
    at(
        NUMBER,
        "a match's scrutinee",
        Former::NatMatch,
        "",
        "Nat",
        "match {hole} | 0 => 0 | pred + 1 => 1 end",
    ),
    at(
        NUMBER,
        "an operation's operand",
        Former::Apply,
        "",
        "Nat",
        "({hole}) + 1",
    ),
];

/// A hole that is a type, in each place a type is written.
const TYPES: &[Context] = &[
    at(
        TYPE,
        "a function type's domain",
        Former::FuncType,
        "",
        "Type",
        "({hole}) -> Nat",
    ),
    at(
        TYPE,
        "a function type's codomain",
        Former::FuncType,
        "",
        "Type",
        "(z: Nat) -> {hole}",
    ),
    at(
        TYPE,
        "a tuple type's field",
        Former::TupleType,
        "",
        "Type",
        "{{hole}, Nat}",
    ),
    at(
        TYPE,
        "a family's parameter",
        Former::InductType,
        "",
        "Type",
        "Option({hole})",
    ),
    at(
        TYPE,
        "a struct type's parameter",
        Former::StructType,
        "",
        "Type",
        "Box({hole})",
    ),
    at(
        TYPE,
        "a list type's element",
        Former::Intrinsic,
        "",
        "Type",
        "List({hole})",
    ),
];

impl Context {
    /// A template with its type, its hole and its other inhabitant filled in.
    fn fill(template: &str, type_: &str, hole: &str, rest: &str) -> String {
        template
            .replace("{T}", type_)
            .replace("{hole}", hole)
            .replace("{rest}", rest)
    }

    fn takes(&self, type_: &str) -> bool {
        self.only.is_empty() || self.only.contains(&type_)
    }
}

/// The contexts `audit` places its rows under: none, where it states them bare alone.
fn contexts_of(audit: Audit) -> &'static [Context] {
    match audit {
        Audit::Typed | Audit::ChainedTyped => TYPED,
        Audit::Arms | Audit::ChainedArms | Audit::Guarded => ARMS,
        Audit::Heads | Audit::ChainedHeads => HEADS,
        Audit::Types | Audit::ChainedTypes => TYPES,
        Audit::Seeds | Audit::Reversed | Audit::Chained | Audit::Substituted => &[],
    }
}

/// The name of each context `audit` places a side of `type_` under.
pub fn names_under(audit: Audit, type_: &str) -> Vec<&'static str> {
    contexts_of(audit)
        .iter()
        .filter(|context| context.only == TYPE || context.takes(type_))
        .map(|context| context.name)
        .collect()
}

/// Two sides at one type, under the binders they are over, each put in the hole of a context that takes the type: the row's binders and its claim.
///
/// A hole that is a type takes every pair, as the argument of a family over its type: `on(left)` against `on(right)`. A side that was itself a type would write a `Type` on each side, each settling a level of its own where the elaborator is not asked to compare them, and a row keeps its levels out of what it asks: a level is a question the elaborator solves and the certifier judges.
fn placed(
    context: &Context,
    (binders, type_): (&str, &str),
    (left, right): (&str, &str),
) -> Option<(String, String)> {
    let lifts = context.only == TYPE;
    if !lifts && !context.takes(type_) {
        return None;
    }
    let (type_, left, right, family) = match lifts {
        true => (
            "Type",
            format!("on({left})"),
            format!("on({right})"),
            format!("on: ({type_}) -> Type"),
        ),
        false => (type_, left.to_owned(), right.to_owned(), String::new()),
    };
    let fill = |template: &str, hole: &str| Context::fill(template, type_, hole, &right);
    let binders = [binders.to_owned(), family, fill(context.binders, &left)]
        .into_iter()
        .filter(|binders| !binders.is_empty())
        .collect::<Vec<_>>()
        .join(", ");

    Some((
        binders,
        claim(
            &fill(context.type_, &left),
            &fill(context.around, &left),
            &fill(context.around, &right),
        ),
    ))
}

/// Two sides at one type in the hole of each context whose hole is in an arm, under `binders`: each context's name, and the row's binders and claim.
pub fn placed_in_arms(
    binders: &str,
    type_: &str,
    left: &str,
    right: &str,
) -> Vec<(&'static str, (String, String))> {
    contexts_of(Audit::Guarded)
        .iter()
        .filter_map(|context| {
            Some((
                context.name,
                placed(context, (binders, type_), (left, right))?,
            ))
        })
        .collect()
}

/// A row under a context: its name, its binders and claim, and whether its seeds derive that it holds.
struct Placed {
    name: String,
    row: (String, String),
    holds: bool,
}

/// Every seed this context's hole takes, under it.
fn rows_under(context: &Context) -> Vec<Placed> {
    SEEDS
        .iter()
        .flat_map(|seeds| {
            seeds.seeds.iter().filter_map(|seed| {
                Some(Placed {
                    name: format!("{} under {}", seed.rule, context.name),
                    row: placed(
                        context,
                        (seeds.binders, seeds.type_),
                        (seed.left, seed.right),
                    )?,
                    holds: seed.holds,
                })
            })
        })
        .collect()
}

/// Every two held seeds that share a side, chained through it ([`Seeds::chained`]) under this context: congruence over transitivity, which neither audit of one law alone asks.
fn chains_under(context: &Context) -> Vec<Placed> {
    SEEDS
        .iter()
        .flat_map(|seeds| {
            seeds
                .chained()
                .into_iter()
                .filter_map(|(name, left, right)| {
                    Some(Placed {
                        name: format!("{name} under {}", context.name),
                        row: placed(context, (seeds.binders, seeds.type_), (left, right))?,
                        holds: true,
                    })
                })
        })
        .collect()
}

/// Hold what `rows_under` states under each context of `audit` to its own side, in both checkers asked alone, but for the rows the table lists.
fn keeps_its_side_under(audit: Audit, rows_under: fn(&Context) -> Vec<Placed>) {
    let stated = contexts_of(audit)
        .iter()
        .map(|context| (context.name, rows_under(context)))
        .filter(|(_, stated)| !stated.is_empty())
        .collect::<Vec<_>>();
    // An audit that generated nothing would pass having asked nothing.
    assert!(!stated.is_empty());
    let found = stated
        .into_iter()
        .flat_map(|(name, stated)| {
            let rows = stated
                .iter()
                .map(|placed| placed.row.clone())
                .collect::<Vec<_>>();
            let answers = asked_alone(STRUCTURAL, name, &rows);
            stated
                .into_iter()
                .zip(answers)
                .filter(|(placed, answers)| *answers != Answers::both(placed.holds))
                .map(|(placed, answers)| (placed.name, answers))
                .collect::<Vec<_>>()
        })
        .collect::<Vec<_>>();
    hold_to_the_table(audit, &found);
}

#[test]
fn every_seed_keeps_its_side_where_a_child_is_typed() {
    keeps_its_side_under(Audit::Typed, rows_under);
}

#[test]
fn every_seed_keeps_its_side_in_an_arm() {
    keeps_its_side_under(Audit::Arms, rows_under);
}

#[test]
fn every_seed_keeps_its_side_at_a_head() {
    keeps_its_side_under(Audit::Heads, rows_under);
}

#[test]
fn every_seed_keeps_its_side_in_a_type() {
    keeps_its_side_under(Audit::Types, rows_under);
}

#[test]
fn every_two_seeds_sharing_a_side_chain_where_a_child_is_typed() {
    keeps_its_side_under(Audit::ChainedTyped, chains_under);
}

#[test]
fn every_two_seeds_sharing_a_side_chain_in_an_arm() {
    keeps_its_side_under(Audit::ChainedArms, chains_under);
}

#[test]
fn every_two_seeds_sharing_a_side_chain_at_a_head() {
    keeps_its_side_under(Audit::ChainedHeads, chains_under);
}

#[test]
fn every_two_seeds_sharing_a_side_chain_in_a_type() {
    keeps_its_side_under(Audit::ChainedTypes, chains_under);
}

/// The marker a context is read back around, by the type its hole takes. Each is a top-level name, so it stands as one free variable wherever the elaborator leaves it, whatever binders it sits under.
const MARKERS: &[(&str, &str)] = &[
    ("Nat", "marker_number"),
    ("(Nat) -> Nat", "marker_function"),
    ("{Nat, Nat}", "marker_record"),
    ("Type", "Marker"),
];

const MARKED: &str = "let marker_number: Nat = 0;
let marker_function(x: Nat) -> Nat => x;
let marker_record: {Nat, Nat} = (0, 0);
let Marker: Type = Nat;";

/// Every node of `term` that holds `marker` as a child.
fn parents_of(term: &Term, marker: &Term, parents: &mut Vec<Term>) {
    recurse(|| {
        for child in children_of(term) {
            if child == *marker {
                parents.push(term.clone());
            }
            parents_of(&child, marker, parents);
        }
    })
}

/// The terms `term` holds directly, as Core's own masking stands them down.
pub fn children_of(term: &Term) -> Vec<Term> {
    let mut visit = Visit::masking(|_, _| None, Term::prop());
    let _ = (**term).traverse(&mut visit);
    visit.take_masked_children()
}

#[test]
fn every_context_places_its_hole_under_the_former_it_names() {
    // Mutation-checked: a list type's element declared under an application is named with the intrinsic node it landed under.
    let contexts = TYPED
        .iter()
        .chain(ARMS)
        .chain(HEADS)
        .chain(TYPES)
        .collect::<Vec<_>>();
    let marked = |context: &Context| {
        *MARKERS
            .iter()
            .find(|(type_, _)| context.takes(type_))
            .expect("a context takes a type a marker has")
    };
    let items = contexts
        .iter()
        .enumerate()
        .map(|(index, context)| {
            let (type_, marker) = marked(context);
            let fill = |template: &str| Context::fill(template, type_, marker, marker);
            format!(
                "let probe{index}({}) -> {} => {};",
                fill(context.binders),
                fill(context.type_),
                fill(context.around)
            )
        })
        .collect::<Vec<_>>()
        .join("\n");
    let entrypoint = format!("{STRUCTURAL}\n{MARKED}\n{items}\nIo/pure(())")
        .parse::<Entrypoint>()
        .expect("the probes parse");
    let program = typecheck_with_prelude(DEFAULT_BUDGET, &entrypoint, &RootSource::none())
        .unwrap_or_else(|refused| {
            panic!("a context does not elaborate around its marker:\n{refused}")
        })
        .program;
    let named = |name: String| Global::Authored(Qualifier::from([name]));

    let placed = contexts
        .iter()
        .map(|context| context.under)
        .collect::<Vec<_>>();
    for (index, context) in contexts.iter().enumerate() {
        let name = named(format!("probe{index}"));
        let body = program
            .definitions
            .items
            .iter()
            .find_map(|item| match item {
                Item::Let(definition) if definition.name == name => Some(&definition.body),
                _ => None,
            })
            .unwrap_or_else(|| panic!("the program defines {}", name.faithful()));
        let marker = Term::instance(named(marked(context).1.to_owned()), Universes::default());

        let mut parents = Vec::new();
        parents_of(body, &marker, &mut parents);
        assert!(
            !parents.is_empty(),
            "`{}`: the elaborator left its marker nowhere in {body:?}",
            context.name
        );
        for parent in &parents {
            assert_eq!(
                former(parent),
                Some(context.under),
                "`{}` places its hole under `{parent:?}`",
                context.name
            );
        }

        // Every former a context is written in is one some context holds a hole under, so none is placed in [`former`] and left without one.
        let mut within = vec![body.clone()];
        while let Some(term) = within.pop() {
            let children = children_of(&term);
            if let (false, Some(former)) = (children.is_empty(), former(&term)) {
                assert!(
                    placed.contains(&former),
                    "`{}` is written in a former no context holds a hole under: `{term:?}`",
                    context.name
                );
            }
            within.extend(children);
        }
    }
}
