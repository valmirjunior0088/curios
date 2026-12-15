//! Every place the grammar nests, taken through every stage at a depth no walk without a bracket survives, or below it where a filed cost holds the growth there, which shows such a walk only where its frames outgrow the room left.
//!
//! A walk over the depth a program writes recurses inside `curios_common::recurse` (`documentation/design/compilation/depth-is-bought-with-stack-not-with-hand-rolled-frames.md`), and nothing but this holds a walk to it. [`held`] answers, for each place a node of a program's tree holds another, how the node beneath stands there and the growth of [`Growth`] that puts a program's depth through that place, matching every form with nothing left to a catch-all: a form or a field the grammar gains does not compile here until it says so. `each_growth_a_place_names_puts_its_depth_there` holds each growth to what its places claim of it, `the_sweep_takes_each_growth_a_place_names` holds the sweep's list to the growths the places name, and `each_growth_compiles_at_its_depth` takes each of them through every stage, a test apiece.

use {
    crate::test_support::*,
    curios_common::Qualifier,
    curios_module::RootSource,
    curios_pipeline::{Fold, Judging},
    curios_surface::{
        Alternative, Apply, Argument, BytesSegment, CasePayloadParam, ConceptField, Elements,
        Entrypoint, Func, FuncParam, FuncSignature, FuncSugarParam, FuncType, FuncTypeParam, Guard,
        HeadlessArm, HeadlessMatch, Infix, LambdaSignature, Let, LetBinding, LetGroup,
        LetSignature, ListEntry, Literal, Match, MatchPattern, MatchPatternField, MatrixArm,
        Nested, Pattern, PatternField, Proj, StructField, StructLit, StructLitEntry,
        StructMatchPattern, StructPattern, Subterm, Term, TopCase, TopConcept, TopInduct, TopItem,
        TopLet, TopMod, TopStruct, TopTest, TopWitness, Tuple, TupleField, TuplePattern, TupleType,
        TupleTypeParam, VariantPattern, WitnessField,
    },
    std::{fs, path::Path},
};

/// The depth every growth a place names is compiled at, past which no walk without a bracket was seen to go on a stage's segment.
const DEPTH: usize = 20_000;

/// How deep the sweep compiles a growth.
enum Depth {
    /// At [`DEPTH`].
    Full,
    /// Below it, at the depth a cost no stage of this sweep removes allows, while the entry of compilation's findings that holds the cost stands.
    Lowered { depth: usize, held_by: &'static str },
}

/// Each growth the sweep takes, with its depth, as one test apiece in [`each_growth_compiles_at_its_depth`] and as [`SWEPT`]: a test is a process of its own, so what one compile holds is given back before the next, and a fault names the growth it ended.
macro_rules! swept {
    ($($test:ident: $growth:ident $(at $depth:literal while $held_by:ident)?;)*) => {
        /// The growths the sweep takes.
        const SWEPT: &[Growth] = &[$(Growth::$growth),*];

        /// The entries the growths swept below [`DEPTH`] are held by, one a growth.
        const HELD_BY: &[&str] = &[$($($held_by,)?)*];

        /// Each growth the sweep takes compiles at its depth through every stage, on a test thread's stack: a walk over its depth that takes no bracket ends the test's process.
        mod each_growth_compiles_at_its_depth {
            use super::*;

            $(
                #[test]
                fn $test() {
                    sweeps(Growth::$growth, swept!(@depth $($depth, $held_by)?));
                }
            )*
        }
    };
    (@depth) => {
        Depth::Full
    };
    (@depth $depth:literal, $held_by:ident) => {
        Depth::Lowered { depth: $depth, held_by: $held_by }
    };
}

swept! {
    parentheses: Parentheses;
    calls: Calls;
    lets: Lets;
    arrow: Arrow;
    arrow_domains: ArrowDomains;
    tuple_types: TupleTypes;
    tuple_type_signatures: TupleTypeSignatures;
    spreads: Spreads;
    list_spreads: ListSpreads;
    bytes_spreads: BytesSpreads;
    byte_atoms: ByteAtoms;
    annotations: Annotations;
    match_heads: MatchHeads;
    guards: Guards;
    let_values: LetValues;
    tests: Tests;
    right_plus: RightPlus at 2_500 while PRODUCTS_ADD;
    left_plus: LeftPlus at 2_500 while PRODUCTS_ADD;
    lambdas: Lambdas at 10_000 while TYPES_NEST;
    bangs: Bangs at 1_000 while TYPES_NEST;
    declarations: Declarations at 2_000 while TYPES_NEST;
    struct_literals: StructLiterals at 250 while TYPES_NEST;
    modules: Modules at 2_500 while MODULES_NEST;
    matches: Matches at 2_500 while MATCHES_NEST;
    headless_matches: HeadlessMatches at 1_250 while MATCHES_NEST;
    bind_guards: BindGuards at 1_250 while MATCHES_NEST;
    tuples: Tuples at 4_000 while PATTERNS_NEST;
    projections: Projections at 4_000 while PATTERNS_NEST;
    tuple_patterns: TuplePatterns at 1_000 while PATTERNS_NEST;
    struct_patterns: StructPatterns at 1_000 while PATTERNS_TAKEN_APART;
    struct_match_patterns: StructMatchPatterns at 1_000 while PATTERNS_TAKEN_APART;
    tuple_match_patterns: TupleMatchPatterns at 1_000 while PATTERNS_TAKEN_APART;
    variant_patterns: VariantPatterns at 500 while CONSTRUCTOR_PATTERNS_NEST;
    variant_match_patterns: VariantMatchPatterns at 500 while CONSTRUCTOR_PATTERNS_NEST;
    list_match_patterns: ListMatchPatterns at 250 while CONSTRUCTOR_PATTERNS_NEST;
    local_functions: LocalFunctions at 500 while LOCAL_FUNCTIONS_CHAIN;
    lists: Lists at 2_000 while LISTS_GENERATED;
}

/// The nestings the text writes and its tree does not keep, so that no place names them: a parenthesis is gone once its term is parsed.
const UNKEPT: &[Growth] = &[Growth::Parentheses];

/// The depth a growth's program is read at to see what its places claim.
const READ_AT: usize = 64;

/// A node of a program's tree.
#[derive(Clone, Copy)]
enum Node<'a> {
    Term(&'a Term),
    Pattern(&'a Pattern),
    MatchPattern(&'a MatchPattern),
    Item(&'a TopItem),
}

/// How a place holds the node beneath it.
#[derive(Clone, Copy, PartialEq)]
enum Place {
    /// A growth's program puts its depth through the place, as [`Reach`] says.
    Grown(Growth, Reach),
    /// What the grammar writes beneath is a leaf: the node holds nothing.
    Leaf,
}

/// How a growth's program puts its depth through a place.
#[derive(Clone, Copy, Debug, PartialEq)]
enum Reach {
    /// The node beneath may hold this place again, as deep as a program writes, and the program nests through it.
    Nests,
    /// The node beneath is of a kind that never holds this place again, and the program stands a deep one beneath it.
    Holds,
}

/// Each node `node` holds, beside the place it stands in.
fn held(node: Node<'_>) -> Vec<(Place, Node<'_>)> {
    match node {
        Node::Term(term) => term_held(term),
        Node::Pattern(pattern) => pattern_held(pattern),
        Node::MatchPattern(pattern) => match_pattern_held(pattern),
        Node::Item(item) => item_held(item),
    }
}

fn term_held(term: &Term) -> Vec<(Place, Node<'_>)> {
    match term.as_subterm() {
        Subterm::Type
        | Subterm::Prop
        | Subterm::Sort
        | Subterm::Name(_)
        | Subterm::Hole(())
        | Subterm::Held(())
        | Subterm::Goal(())
        | Subterm::Derive(())
        | Subterm::ProofLiteral(_)
        | Subterm::NumLit(_) => Vec::new(),
        Subterm::Literal(literal) => match literal {
            Literal::Bool(_) | Literal::Flt(_) => Vec::new(),
            Literal::Bytes(segments) => segments
                .iter()
                .map(|segment| match segment {
                    BytesSegment::Atom(atom) => (
                        Place::Grown(Growth::ByteAtoms, Reach::Holds),
                        Node::Term(atom),
                    ),
                    BytesSegment::Spread(spread) => (
                        Place::Grown(Growth::BytesSpreads, Reach::Nests),
                        Node::Term(spread),
                    ),
                })
                .collect(),
            Literal::List(entries) => entries
                .iter()
                .map(|entry| match entry {
                    ListEntry::Elem(element) => (
                        Place::Grown(Growth::Lists, Reach::Nests),
                        Node::Term(element),
                    ),
                    ListEntry::Spread(spread) => (
                        Place::Grown(Growth::ListSpreads, Reach::Nests),
                        Node::Term(spread),
                    ),
                })
                .collect(),
        },
        Subterm::Intrinsic(_) => unreachable!(
            "a program's text writes no intrinsic: `Entrypoint::trivial` and a respelling of Curios/Core build one"
        ),
        Subterm::FuncType(FuncType { params, output }) => {
            let mut held =
                func_type_params(params, Place::Grown(Growth::ArrowDomains, Reach::Nests));
            held.push((
                Place::Grown(Growth::Arrow, Reach::Nests),
                Node::Term(output),
            ));
            held
        }
        Subterm::Func(Func { params, body }) => {
            let mut held = func_params(params);
            held.push((
                Place::Grown(Growth::Lambdas, Reach::Nests),
                Node::Term(body),
            ));
            held
        }
        Subterm::Apply(Apply { head, arguments }) => {
            let mut held = vec![(
                Place::Grown(Growth::Lambdas, Reach::Nests),
                Node::Term(head),
            )];
            held.extend(called(arguments, Place::Grown(Growth::Calls, Reach::Nests)));
            held
        }
        Subterm::TupleType(TupleType { fields }) => fields
            .iter()
            .flat_map(|field| {
                tuple_type_param(
                    field,
                    Place::Grown(Growth::TupleTypes, Reach::Nests),
                    Place::Grown(Growth::TupleTypeSignatures, Reach::Nests),
                )
            })
            .collect(),
        Subterm::Tuple(Tuple { fields }) => fields
            .iter()
            .flat_map(|field| tuple_field(field, Place::Grown(Growth::Tuples, Reach::Nests)))
            .collect(),
        Subterm::Proj(Proj { head, field: _ }) => vec![(
            Place::Grown(Growth::Projections, Reach::Nests),
            Node::Term(head),
        )],
        Subterm::StructLit(StructLit {
            head: _,
            params,
            spread,
            entries,
        }) => {
            let mut held = params
                .iter()
                .flat_map(|params| {
                    called(params, Place::Grown(Growth::StructLiterals, Reach::Nests))
                })
                .collect::<Vec<_>>();
            held.extend(spread.iter().map(|spread| {
                (
                    Place::Grown(Growth::Spreads, Reach::Nests),
                    Node::Term(spread),
                )
            }));
            for entry in entries {
                match entry {
                    StructLitEntry::Field(field) | StructLitEntry::Implicit(field) => {
                        held.extend(tuple_field(
                            field,
                            Place::Grown(Growth::StructLiterals, Reach::Nests),
                        ));
                    }
                    StructLitEntry::Use(used) => held.push((
                        Place::Grown(Growth::StructLiterals, Reach::Nests),
                        Node::Term(used),
                    )),
                }
            }
            held
        }
        Subterm::Match(Match { head, arms }) => {
            let mut held = vec![(
                Place::Grown(Growth::MatchHeads, Reach::Nests),
                Node::Term(head),
            )];
            for MatrixArm {
                first,
                others,
                guards,
                body,
            } in arms
            {
                held.extend(alternatives(first, others));
                held.extend(guards.iter().flat_map(guard));
                held.push((
                    Place::Grown(Growth::Matches, Reach::Nests),
                    Node::Term(body),
                ));
            }
            held
        }
        Subterm::HeadlessMatch(HeadlessMatch { arms, default }) => {
            let mut held = Vec::new();
            for HeadlessArm { guards, body } in arms {
                held.extend(guards.iter().flat_map(guard));
                held.push((
                    Place::Grown(Growth::HeadlessMatches, Reach::Nests),
                    Node::Term(body),
                ));
            }
            held.push((
                Place::Grown(Growth::HeadlessMatches, Reach::Nests),
                Node::Term(default),
            ));
            held
        }
        Subterm::Let(Let { groups, tail }) => {
            let mut held = groups
                .iter()
                .flat_map(|LetGroup { members }| members)
                .flat_map(
                    |LetBinding {
                         word: _,
                         binder,
                         signature,
                     }| {
                        let mut held = vec![(
                            Place::Grown(Growth::TuplePatterns, Reach::Holds),
                            Node::Pattern(binder),
                        )];
                        held.extend(signature_held(signature, Local));
                        held
                    },
                )
                .collect::<Vec<_>>();
            held.push((Place::Grown(Growth::Lets, Reach::Nests), Node::Term(tail)));
            held
        }
        Subterm::Bang(acted) => {
            vec![(Place::Grown(Growth::Bangs, Reach::Nests), Node::Term(acted))]
        }
        Subterm::Infix(Infix { op: _, left, right }) => vec![
            (
                Place::Grown(Growth::LeftPlus, Reach::Nests),
                Node::Term(left),
            ),
            (
                Place::Grown(Growth::RightPlus, Reach::Nests),
                Node::Term(right),
            ),
        ],
        Subterm::Form(never) => match *never {},
    }
}

/// Where a `let`'s signature stands: in a term, where a `let` may stand beneath its own value again, or at the top level, where none does.
#[derive(Clone, Copy)]
enum Scope {
    Local,
    TopLevel,
}
use Scope::*;

fn signature_held(signature: &LetSignature, scope: Scope) -> Vec<(Place, Node<'_>)> {
    let (types, value, body) = match scope {
        Local => (
            Place::Grown(Growth::Tuples, Reach::Holds),
            Place::Grown(Growth::LetValues, Reach::Nests),
            Place::Grown(Growth::LocalFunctions, Reach::Nests),
        ),
        TopLevel => (
            Place::Grown(Growth::TupleTypes, Reach::Holds),
            Place::Grown(Growth::Arrow, Reach::Holds),
            Place::Grown(Growth::Calls, Reach::Holds),
        ),
    };
    match signature {
        LetSignature::Name { type_, body: named } => {
            let mut held = type_
                .iter()
                .map(|type_| (types, Node::Term(type_)))
                .collect::<Vec<_>>();
            held.push((value, Node::Term(named)));
            held
        }
        LetSignature::Func(FuncSignature {
            params,
            output,
            body: defined,
        }) => {
            let mut held = params
                .iter()
                .flat_map(|param| sugar_param(param, types))
                .collect::<Vec<_>>();
            held.push((types, Node::Term(output)));
            held.push((body, Node::Term(defined)));
            held
        }
        LetSignature::Lambda(LambdaSignature {
            params,
            output,
            body: defined,
        }) => {
            let mut held = func_params(params);
            held.extend(output.iter().map(|output| (types, Node::Term(output))));
            held.push((body, Node::Term(defined)));
            held
        }
    }
}

/// A parameter of a `let`'s or a `satisfy`'s signature: a premise, or a binder and its type.
fn sugar_param(param: &FuncSugarParam, types: Place) -> Vec<(Place, Node<'_>)> {
    match param {
        FuncSugarParam::Premise(premise) => vec![(types, Node::Term(premise))],
        FuncSugarParam::Bound {
            implicit: _,
            binder,
            type_,
        } => vec![
            (
                Place::Grown(Growth::StructPatterns, Reach::Holds),
                Node::Pattern(binder),
            ),
            (types, Node::Term(type_)),
        ],
    }
}

fn func_type_params(params: &[FuncTypeParam], place: Place) -> Vec<(Place, Node<'_>)> {
    params
        .iter()
        .map(
            |FuncTypeParam {
                 plicity: _,
                 binder: _,
                 type_,
             }| (place, Node::Term(type_)),
        )
        .collect()
}

fn func_params(params: &[FuncParam]) -> Vec<(Place, Node<'_>)> {
    params
        .iter()
        .flat_map(
            |FuncParam {
                 plicity: _,
                 pattern,
                 annotation,
             }| {
                let mut held = vec![(
                    Place::Grown(Growth::StructPatterns, Reach::Holds),
                    Node::Pattern(pattern),
                )];
                held.extend(annotation.iter().map(|annotation| {
                    (
                        Place::Grown(Growth::Annotations, Reach::Nests),
                        Node::Term(annotation),
                    )
                }));
                held
            },
        )
        .collect()
}

fn called(arguments: &[Argument], place: Place) -> Vec<(Place, Node<'_>)> {
    arguments
        .iter()
        .map(|Argument { term, plicity: _ }| (place, Node::Term(term)))
        .collect()
}

/// A field of a tuple type or a structure: its type at `place`, and the parameters' types of a signature written for it at `signature`.
fn tuple_type_param(
    param: &TupleTypeParam,
    place: Place,
    signature: Place,
) -> Vec<(Place, Node<'_>)> {
    let TupleTypeParam {
        binder: _,
        func_params,
        type_,
    } = param;
    let mut held = func_params
        .iter()
        .flat_map(|params| func_type_params(params, signature))
        .collect::<Vec<_>>();
    held.push((place, Node::Term(type_)));
    held
}

/// A field of a tuple or a structure literal: its value at `place`, and the parameters of a function written for it.
fn tuple_field(field: &TupleField, place: Place) -> Vec<(Place, Node<'_>)> {
    let TupleField {
        label: _,
        func_params: params,
        value,
    } = field;
    let mut held = params
        .iter()
        .flat_map(|params| func_params(params))
        .collect::<Vec<_>>();
    held.push((place, Node::Term(value)));
    held
}

fn alternatives<'a>(first: &'a Alternative, others: &'a [Alternative]) -> Vec<(Place, Node<'a>)> {
    std::iter::once(first)
        .chain(others)
        .map(|Alternative { pattern, span: _ }| {
            (
                Place::Grown(Growth::TupleMatchPatterns, Reach::Holds),
                Node::MatchPattern(pattern),
            )
        })
        .collect()
}

fn guard(guard: &Guard) -> Vec<(Place, Node<'_>)> {
    match guard {
        Guard::Holds(condition) => vec![(
            Place::Grown(Growth::Guards, Reach::Nests),
            Node::Term(condition),
        )],
        Guard::Binds { pattern, value } => {
            let Alternative { pattern, span: _ } = &**pattern;
            vec![
                (
                    Place::Grown(Growth::VariantMatchPatterns, Reach::Holds),
                    Node::MatchPattern(pattern),
                ),
                (
                    Place::Grown(Growth::BindGuards, Reach::Nests),
                    Node::Term(value),
                ),
            ]
        }
    }
}

fn pattern_held(pattern: &Pattern) -> Vec<(Place, Node<'_>)> {
    match pattern {
        Pattern::Binder(_) | Pattern::Wildcard(_) => Vec::new(),
        Pattern::Tuple(TuplePattern { fields, span: _ }) => fields
            .iter()
            .map(|PatternField { label: _, value }| {
                (
                    Place::Grown(Growth::TuplePatterns, Reach::Nests),
                    Node::Pattern(value),
                )
            })
            .collect(),
        Pattern::Struct(StructPattern { head: _, fields }) => fields
            .iter()
            .map(|(_, PatternField { label: _, value })| {
                (
                    Place::Grown(Growth::StructPatterns, Reach::Nests),
                    Node::Pattern(value),
                )
            })
            .collect(),
        Pattern::Variant(VariantPattern { tag: _, args }) => args
            .iter()
            .map(|(_, arg)| {
                (
                    Place::Grown(Growth::VariantPatterns, Reach::Nests),
                    Node::Pattern(arg),
                )
            })
            .collect(),
    }
}

fn match_pattern_held(pattern: &MatchPattern) -> Vec<(Place, Node<'_>)> {
    match pattern {
        MatchPattern::Binder(_)
        | MatchPattern::Wildcard(_)
        | MatchPattern::Bool(_)
        | MatchPattern::Char(_)
        | MatchPattern::Str(_)
        | MatchPattern::Numeral(_)
        | MatchPattern::Successor {
            predecessor: _,
            step: _,
        } => Vec::new(),
        MatchPattern::Form(never) => match *never {},
        MatchPattern::Variant { tag: _, args } => args
            .iter()
            .flat_map(|(_, arg)| {
                slot_held(
                    arg,
                    Place::Grown(Growth::VariantMatchPatterns, Reach::Nests),
                )
            })
            .collect(),
        MatchPattern::Tuple(fields) => fields
            .iter()
            .map(|MatchPatternField { label: _, value }| {
                (
                    Place::Grown(Growth::TupleMatchPatterns, Reach::Nests),
                    Node::MatchPattern(value),
                )
            })
            .collect(),
        MatchPattern::Struct(StructMatchPattern { head: _, fields }) => fields
            .iter()
            .map(|(_, MatchPatternField { label: _, value })| {
                (
                    Place::Grown(Growth::StructMatchPatterns, Reach::Nests),
                    Node::MatchPattern(value),
                )
            })
            .collect(),
        MatchPattern::List(elements) => run(
            elements,
            Place::Grown(Growth::ListMatchPatterns, Reach::Nests),
        ),
        // An element of a packed run is a pattern at `Byte`, whose patterns hold none.
        MatchPattern::Bytes(elements) => run(elements, Place::Leaf),
    }
}

fn slot_held(nested: &Nested, place: Place) -> Vec<(Place, Node<'_>)> {
    match nested {
        Nested::Slot(_) => Vec::new(),
        Nested::Pattern(pattern) => vec![(place, Node::MatchPattern(pattern))],
    }
}

/// The elements of a run under `[` or `0x[`; its rest is a name or `_`.
fn run(elements: &Elements, place: Place) -> Vec<(Place, Node<'_>)> {
    let (first, then) = match elements {
        Elements::Closed(elements) => (None, elements.as_slice()),
        Elements::Open {
            first,
            then,
            rest: _,
        } => (Some(first), then.as_slice()),
    };
    first
        .into_iter()
        .chain(then)
        .flat_map(|element| slot_held(element, place))
        .collect()
}

fn item_held(item: &TopItem) -> Vec<(Place, Node<'_>)> {
    match item {
        TopItem::Use(_) | TopItem::Foreign(_) | TopItem::Broken(_) => Vec::new(),
        TopItem::Mod(TopMod {
            doc: _,
            span: _,
            vis_pub: _,
            label: _,
            module,
        }) => module
            .iter()
            .flat_map(|module| &module.items)
            .map(|item| {
                (
                    Place::Grown(Growth::Modules, Reach::Nests),
                    Node::Item(item),
                )
            })
            .collect(),
        TopItem::Let(lets) => lets
            .iter()
            .flat_map(
                |TopLet {
                     word: _,
                     doc: _,
                     core: (),
                     vis_pub: _,
                     label: _,
                     signature,
                 }| signature_held(signature, TopLevel),
            )
            .collect(),
        TopItem::Induct(inducts) => {
            let at = Place::Grown(Growth::Declarations, Reach::Holds);
            inducts
                .iter()
                .flat_map(
                    |TopInduct {
                         word: _,
                         doc: _,
                         core: (),
                         vis_pub: _,
                         rep_pub: _,
                         label: _,
                         params,
                         indices,
                         result_sort,
                         cases,
                     }| {
                        let mut held = func_type_params(params, at);
                        held.extend(indices.iter().map(|(_, index)| (at, Node::Term(index))));
                        held.push((at, Node::Term(result_sort)));
                        for TopCase {
                            doc: _,
                            label: _,
                            payload,
                            target,
                        } in cases
                        {
                            held.extend(payload.iter().map(
                                |CasePayloadParam {
                                     plicity: _,
                                     binder: _,
                                     type_,
                                 }| (at, Node::Term(type_)),
                            ));
                            held.extend(
                                target.iter().flatten().map(|index| (at, Node::Term(index))),
                            );
                        }
                        held
                    },
                )
                .collect()
        }
        TopItem::Struct(structs) => {
            let at = Place::Grown(Growth::Declarations, Reach::Holds);
            structs
                .iter()
                .flat_map(
                    |TopStruct {
                         word: _,
                         doc: _,
                         core: (),
                         vis_pub: _,
                         rep_pub: _,
                         label: _,
                         params,
                         result_sort,
                         fields,
                     }| {
                        let mut held = func_type_params(params, at);
                        held.push((at, Node::Term(result_sort)));
                        held.extend(fields.iter().flat_map(
                            |StructField {
                                 doc: _,
                                 plicity: _,
                                 param,
                             }| tuple_type_param(param, at, at),
                        ));
                        held
                    },
                )
                .collect()
        }
        TopItem::Concept(concepts) => {
            let at = Place::Grown(Growth::Declarations, Reach::Holds);
            concepts
                .iter()
                .flat_map(
                    |TopConcept {
                         word: _,
                         doc: _,
                         core: (),
                         vis_pub: _,
                         rep_pub: _,
                         label: _,
                         params,
                         result_sort,
                         fields,
                     }| {
                        let mut held = func_type_params(params, at);
                        held.push((at, Node::Term(result_sort)));
                        for ConceptField {
                            doc: _,
                            plicity: _,
                            binder: _,
                            func_params,
                            type_,
                        } in fields
                        {
                            held.extend(
                                func_params
                                    .iter()
                                    .flat_map(|params| func_type_params(params, at)),
                            );
                            held.push((at, Node::Term(type_)));
                        }
                        held
                    },
                )
                .collect()
        }
        TopItem::Witness(witnesses) => {
            let at = Place::Grown(Growth::Declarations, Reach::Holds);
            witnesses
                .iter()
                .flat_map(
                    |TopWitness {
                         word: _,
                         doc: _,
                         params,
                         concept: _,
                         args,
                         head: _,
                         body,
                     }| {
                        let mut held = params
                            .iter()
                            .flat_map(|param| sugar_param(param, at))
                            .collect::<Vec<_>>();
                        held.extend(args.iter().flat_map(|args| called(args, at)));
                        for WitnessField {
                            label: _,
                            func_params: params,
                            value,
                        } in body.iter().flatten()
                        {
                            held.extend(params.iter().flat_map(|params| func_params(params)));
                            held.push((at, Node::Term(value)));
                        }
                        held
                    },
                )
                .collect()
        }
        TopItem::Test(TopTest {
            word: _,
            core: (),
            label: _,
            body,
        }) => vec![(Place::Grown(Growth::Tests, Reach::Holds), Node::Term(body))],
    }
}

/// The nodes a program's tree stands on: its items, and its final term.
fn roots(entrypoint: &Entrypoint) -> Vec<Node<'_>> {
    let Entrypoint { module, tail } = entrypoint;
    module
        .items
        .iter()
        .map(Node::Item)
        .chain([Node::Term(tail)])
        .collect()
}

/// The levels beneath `node`, itself the first.
fn height(node: Node<'_>) -> usize {
    1 + held(node)
        .into_iter()
        .map(|(_, beneath)| height(beneath))
        .max()
        .unwrap_or(0)
}

/// The most places `growth` nests through that one path from `node` passes.
fn nesting(growth: Growth, node: Node<'_>) -> usize {
    held(node)
        .into_iter()
        .map(|(place, beneath)| {
            usize::from(place == Place::Grown(growth, Reach::Nests)) + nesting(growth, beneath)
        })
        .max()
        .unwrap_or(0)
}

/// The most levels beneath a place `growth` holds through in `node`.
fn holding(growth: Growth, node: Node<'_>) -> usize {
    held(node)
        .into_iter()
        .map(
            |(place, beneath)| match place == Place::Grown(growth, Reach::Holds) {
                true => height(beneath),
                false => holding(growth, beneath),
            },
        )
        .max()
        .unwrap_or(0)
}

/// Each growth the places of `node` and of every node beneath it name, with how it reaches there, that each leaf place holds a leaf asserted.
fn named(node: Node<'_>, names: &mut Vec<(Growth, Reach)>) {
    for (place, beneath) in held(node) {
        match place {
            Place::Leaf => assert!(
                held(beneath).is_empty(),
                "a leaf place holds a node that holds another"
            ),
            Place::Grown(growth, reach) if !names.contains(&(growth, reach)) => {
                names.push((growth, reach))
            }
            Place::Grown(_, _) => {}
        }
        named(beneath, names);
    }
}

/// `growth`'s program at `size`, parsed.
fn parsed(growth: Growth, size: usize) -> Entrypoint {
    grown(growth, size)
        .parse::<Entrypoint>()
        .unwrap_or_else(|error| panic!("{growth:?} at {size} parses: {}", error.format()))
}

/// Each growth a place names in any growth's program read at [`READ_AT`], with how it reaches there.
fn names() -> Vec<(Growth, Reach)> {
    let mut names = Vec::new();
    for growth in Growth::ALL {
        let entrypoint = parsed(growth, READ_AT);
        for root in roots(&entrypoint) {
            named(root, &mut names);
        }
    }
    names
}

/// Whether `source` compiles through every stage, Binaryen and Cranelift included, and where it declares a test, as the program of its tests too: a test's body is compiled by no other build.
fn compiled(source: &str) -> Result<(), String> {
    compile(source)?;
    let entrypoint = source
        .parse::<Entrypoint>()
        .map_err(|error| error.format())?;
    if !entrypoint
        .module
        .items
        .iter()
        .any(|item| matches!(item, TopItem::Test(_)))
    {
        return Ok(());
    }
    let program = Fold::new(&Judging::default(), &[], None)
        .tests(
            &entrypoint,
            &RootSource::none().tested(),
            vec![Qualifier::empty()],
            |_| {},
            |_| {},
        )
        .map_err(|refused| refused.to_string())?;
    let (module, foreigns) = program
        .compiled
        .ok_or("a test program that declares a test is built, and this one was not")?;
    to_compiled(&module, foreigns).map(|_| ())
}

/// Each growth a place names puts its depth there: read at [`READ_AT`], its program passes that many places it nests through along one path where a place names it nesting, and stands that many levels beneath a place it holds through where one names it holding.
#[test]
fn each_growth_a_place_names_puts_its_depth_there() {
    let short = names()
        .into_iter()
        .filter_map(|(growth, reach)| {
            let entrypoint = parsed(growth, READ_AT);
            let reached = roots(&entrypoint)
                .into_iter()
                .map(|root| match reach {
                    Reach::Nests => nesting(growth, root),
                    Reach::Holds => holding(growth, root),
                })
                .max()
                .unwrap_or(0);
            (reached < READ_AT)
                .then(|| format!("{growth:?} {reach:?} {reached} levels at {READ_AT}"))
        })
        .collect::<Vec<_>>();
    assert_eq!(short, Vec::<String>::new());
}

/// The sweep takes each growth a place names and each nesting the tree does not keep, once, and no other.
#[test]
fn the_sweep_takes_each_growth_a_place_names() {
    let mut named = UNKEPT.to_vec();
    for (growth, _) in names() {
        if !named.contains(&growth) {
            named.push(growth);
        }
    }
    let unswept = named
        .iter()
        .filter(|growth| !SWEPT.contains(growth))
        .collect::<Vec<_>>();
    let unnamed = SWEPT
        .iter()
        .filter(|growth| !named.contains(growth))
        .collect::<Vec<_>>();
    assert_eq!((unswept, unnamed), (Vec::new(), Vec::new()));
    assert_eq!(SWEPT.len(), named.len(), "a growth the sweep takes twice");
}

/// Each entry a growth is swept below [`DEPTH`] under stands in compilation's findings, titled as it names it, so that a growth is swept at its full depth again once its entry is dropped.
#[test]
fn each_entry_a_growth_is_swept_lower_under_is_filed() {
    let path = Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("../documentation/roadmap/compilation/000-findings.md");
    let findings = fs::read_to_string(&path).expect("compilation's findings are readable");
    let unfiled = HELD_BY
        .iter()
        .filter(|held_by| {
            held_by
                .strip_prefix("compilation's findings, ")
                .is_none_or(|title| !findings.contains(&format!("- **{title}.**")))
        })
        .collect::<Vec<_>>();
    assert_eq!(unfiled, Vec::<&&str>::new());
}

/// `growth`'s program at `depth`, compiled through every stage; a refusal of a lowered one names the entry it is lowered under.
fn sweeps(growth: Growth, depth: Depth) {
    match depth {
        Depth::Full => assert_eq!(compiled(&grown(growth, DEPTH)), Ok(()), "{growth:?}"),
        Depth::Lowered { depth, held_by } => assert_eq!(
            compiled(&grown(growth, depth)),
            Ok(()),
            "{growth:?} at {depth}, lowered while {held_by} stands"
        ),
    }
}
