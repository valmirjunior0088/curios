use {
    super::{
        BINDER_FOLLOWS_IMPLICIT, BINDER_STATES_ITS_TYPE, Grammar, LABEL_HAS_A_NAME,
        PARAMETER_IS_A_PATTERN, PATTERN_TAKES_NO_USE, Read, TAG_HAS_A_NAME, begins_a_name,
        digit_led, member_ends, members, omissible, parse_binder_label, parse_block_str,
        parse_declared_member, parse_field_equals, parse_keyword, parse_label, parse_leave,
        parse_line_str, parse_literal, parse_mark, parse_name, parse_named_premise,
        parse_nat_digits, parse_number, parse_place, parse_qualified_name, parse_quoted_char,
        parse_result_type, parse_word_raw, refuse_unnameable, refused, require_space, sugar,
        unbindable,
    },
    crate::{
        Binder, Blank, Child, Dialect, Elements, FuncParam, FuncType, FuncTypeParam, Label,
        MatchPattern, MatchPatternField, NatLiteral, Nested, Pattern, PatternField, Slot,
        StructMatchPattern, StructPattern, Subterm, Term, TuplePattern, VariantPattern, parse_term,
        parse_whitespace,
    },
    curios_common::{Keyword, Plicity, Standing, recurse},
    curios_parse::{
        Mark, Parsed, Parser, ParserState, commit, fail, fail_at, fail_from, is_blank, look_ahead,
        many0, many1, mark, memoize, not_ahead, placed, preceded_by_space, production, pure,
        refusal, sep_by0_trailing, sep_by1_trailing, take_exact, take_n, take_while, uncommit,
    },
    std::iter,
};

// One Π-binder: `use Concept(args)`, under no mark `label: type` or the type alone, or under `@` `label: type`. A word no term can read, written with its type, is read and its report held ([`parse_unreadable_binder`]): the list is a lambda's as readily until the arrow after it says it is a function type's, which raises it.
pub fn parse_func_type_param<'a, D: Grammar>(
    state: ParserState<'a>,
) -> Parsed<'a, Read<FuncTypeParam<D>>> {
    mark()
        .and(parse_mark)
        .flat_map(|(start, plicity)| {
            let member = match plicity {
                Plicity::Witness => parse_named_premise(start).boxed(),
                Plicity::Explicit | Plicity::Implicit => parse_unreadable_binder::<_, D>
                    .or(parse_declared_member(start, plicity))
                    .boxed(),
            };
            member.map(move |read| {
                read.map(|(binder, type_)| FuncTypeParam {
                    plicity,
                    binder,
                    type_,
                })
            })
        })
        .parse(state)
}

pub fn parse_func_type<'a, D: Grammar>(state: ParserState<'a>) -> Parsed<'a, Term<D>> {
    parse_arrow::<D>
        .map(|type_| Subterm::FuncType(type_).into())
        .parse(state)
}

/// A function type as the parameters and the result it is: what a term reads as one, and what a `foreign` of Curios/Core states past its name.
pub fn parse_arrow<'a, D: Grammar>(state: ParserState<'a>) -> Parsed<'a, FuncType<D>> {
    uncommit(
        parse_literal("(")
            .and_keep(sep_by0_trailing(parse_func_type_param, || {
                parse_literal(",")
            }))
            .and_drop(parse_literal(")"))
            .and_drop(parse_literal("->")),
    )
    // Past the arrow this is a function type, so a member it refuses is its own to report, and its result a type, never a lambda, so a `=>` past it ends the type.
    .flat_map(members)
    .and(parse_result_type::<D>)
    .map(|(params, output)| FuncType { params, output })
    .parse(state)
}

// A field's label, under the decorator Curios/Core may write before it as before a binder: [`parse_label`], not [`parse_binder_label`], since a projection reads the label whatever a later field makes of the word — `.Type` reads a field a later field's `Type` never could.
pub fn parse_decorated_label<'a, D: Grammar>(state: ParserState<'a>) -> Parsed<'a, Binder<D>> {
    D::parse_fields
        .and(parse_label)
        .map(|(core, label)| Binder { core, label })
        .parse(state)
}

// Where a pattern binds the part it reaches: a binder's word, or `_`, which binds nothing, under the decorator Curios/Core may write before either stating the rest of the label Core keeps for the binder its position takes (see [`Binder`]); a program's grammar reads no decorator. `let`, lambda, function-definition-sugar and field-sugar parameters read a full `Pattern` around it (see `parse_pattern`), and match arms a full `MatchPattern` (see `parse_match_pattern`). A decorator no word follows fails back, so whatever else may stand where the binder does is still read.
pub fn parse_slot<'a, D: Grammar>(state: ParserState<'a>) -> Parsed<'a, Slot<D>> {
    D::parse_fields
        .and(parse_binder_label)
        .map(|(core, label)| slot_of(core, label))
        .parse(state)
}

/// What a word read where a pattern binds stands for, under the decorator before it: `_`, which binds nothing, or the binder it names.
pub fn slot_of<D: Dialect>(core: D::Fields, label: Label) -> Slot<D> {
    match label.as_str() {
        "_" => Slot::Wildcard(Blank {
            core,
            span: label.span().cloned(),
        }),
        _ => Slot::Binder(Binder { core, label }),
    }
}

// The committing prefix of a labeled pattern field: `label =`. It fails recoverably, so a positional field that merely starts with an identifier backtracks cleanly — mirrors `parse_tuple_field_prefix`, with no definition-sugar form (a pattern field is never itself a function).
pub fn parse_pattern_field_prefix<'a>(state: ParserState<'a>) -> Parsed<'a, Label> {
    commit(refuse_unnameable(LABEL_HAS_A_NAME, parse_field_equals))
        .and_keep(parse_label)
        .and_drop(parse_literal("="))
        .parse(state)
}

// A tuple-pattern / struct-pattern field: `label = pattern` or a bare positional pattern — the literal mirror of `parse_tuple_field`, with `Term` replaced by `Pattern`. A structure's bare entry, `Name { x, y }`, is read here as a pattern with no label, and elaboration reads its word as the field's name.
pub fn parse_pattern_field<'a, D: Grammar>(state: ParserState<'a>) -> Parsed<'a, PatternField<D>> {
    parse_pattern_field_prefix
        .and(parse_pattern::<D>)
        .map(|(label, value)| PatternField {
            label: Some(label),
            value: value.into(),
        })
        .or(parse_pattern::<D>.map(|value| PatternField {
            label: None,
            value: value.into(),
        }))
        .parse(state)
}

// A tuple pattern `(p1, p2, …)` / `(label = p, …)`, or `()` of no fields — the literal mirror of `parse_tuple` and `parse_empty_tuple`, with `Term` replaced by `Pattern`. A bare `(p)` with no comma is not a one-element tuple pattern (the language has no such thing, exactly like tuple literals) — it falls through to the parenthesized-pattern case in `parse_pattern` below, and a labeled field alone, which that case does not read, is refused for its comma, as a literal's is.
pub fn parse_tuple_pattern<'a, D: Grammar>(state: ParserState<'a>) -> Parsed<'a, Pattern<D>> {
    sugar::<D, _>(
        placed(tuple_pattern_fields::<D>).map(|(span, fields)| TuplePattern {
            fields,
            span: Some(span),
        }),
    )
    .map(Pattern::Tuple)
    .parse(state)
}

// What [`parse_tuple_pattern`] reads between and including its parentheses.
fn tuple_pattern_fields<'a, D: Grammar>(
    state: ParserState<'a>,
) -> Parsed<'a, Vec<PatternField<D>>> {
    parse_literal("(")
        .and_keep(parse_pattern_field::<D>)
        .and_drop(parse_literal(","))
        .and(sep_by0_trailing(parse_pattern_field::<D>, || {
            parse_literal(",")
        }))
        .map(|(first, rest)| iter::once(first).chain(rest).collect::<Vec<_>>())
        .or(parse_literal("(").map(|_| Vec::new()))
        .and_drop(parse_literal(")"))
        .parse(state)
}

// A struct pattern `Name { x, y, … }` / `Name { label = p, … }` — mirrors `parse_struct_lit`, but with no `(args)` head-parameter form: the written head is resolved as a literal's is and held to the structure its scrutinee's type is (`LoweredPattern::Struct`).
pub fn parse_struct_pattern<'a, D: Grammar>(state: ParserState<'a>) -> Parsed<'a, Pattern<D>> {
    struct_pattern::<D>(false).parse(state)
}

/// What refuses a `let`'s struct pattern that reaches something other than its closing brace.
const UNCLOSED_STRUCT_PATTERN: &[&str] = &[
    "a struct pattern closes with `}`",
    "a `let` reads `Name { … }` as its binder",
];

// A struct pattern's field: [`parse_pattern_field`] under the mark it is written under, a hidden field under `@`, as a literal's entry is. `use` is refused by its rule, where `committed` says the text is a struct pattern's alone: a field is plain or `@`.
fn parse_struct_pattern_field<'a, D: Grammar>(
    committed: bool,
) -> impl Parser<'a, (Plicity, PatternField<D>)> {
    move |state: ParserState<'a>| {
        mark()
            .and(parse_mark)
            .flat_map(move |(start, plicity)| match (plicity, committed) {
                (Plicity::Explicit | Plicity::Implicit, _) => parse_pattern_field::<D>
                    .map(move |field| (plicity, field))
                    .boxed(),
                (Plicity::Witness, true) => commit(fail_from(&start, PATTERN_TAKES_NO_USE)).boxed(),
                (Plicity::Witness, false) => fail_from(&start, PATTERN_TAKES_NO_USE).boxed(),
            })
            .parse(state)
    }
}

/// What refuses a parameter written after a `let`'s name in other brackets than its list's.
pub const PARAMETERS_SHARE_ONE_LIST: &[&str] = &[
    "a definition's parameters stand in one list, after its name",
    "an implicit parameter is marked `@` there, as in `(@A: Type, a: A)`",
];

// Past `Name {` after a `let`, a parameter as other languages write an implicit one, `{A: Type}`, refused at its text. It is told from a struct pattern whose field was given a `:` by what follows the brace: another list, which a pattern's never is. Nothing is read where there is none.
pub fn refuse_braced_parameter<'a, D: Grammar>(state: ParserState<'a>) -> Parsed<'a, ()> {
    look_ahead(
        placed(sep_by1_trailing(
            || {
                many1(parse_label)
                    .and_drop(parse_literal(":"))
                    .and_drop(uncommit(parse_term::<D>))
            },
            || parse_literal(","),
        ))
        .and_drop(parse_literal("}"))
        .and_drop(
            parse_literal("(")
                .or(parse_literal("{"))
                .or(parse_literal("[")),
        ),
    )
    .map(|(at, _)| Some(at))
    .or(pure(None))
    .flat_map(|read| match read {
        Some(at) => fail_at(&at, PARAMETERS_SHARE_ONE_LIST).boxed(),
        None => pure(()).boxed(),
    })
    .parse(state)
}

// [`parse_struct_pattern`], committed past `Name {` where `committed` says the brace discriminates it. Uncommitted it keeps the token's own refusal, since it is then one guess among the alternatives a sibling may improve on.
fn struct_pattern<'a, D: Grammar>(committed: bool) -> impl Parser<'a, Pattern<D>> {
    let fields = move || {
        sep_by0_trailing(
            move || parse_struct_pattern_field::<D>(committed),
            || parse_literal(","),
        )
    };
    let rest = match committed {
        true => commit(
            refuse_braced_parameter::<D>
                .and_keep(fields())
                .and_drop(parse_literal("}").map_err(UNCLOSED_STRUCT_PATTERN)),
        )
        .boxed(),
        false => fields().and_drop(parse_literal("}")).boxed(),
    };

    move |state: ParserState<'a>| {
        sugar::<D, _>(
            parse_name
                .and_drop(parse_literal("{"))
                .and(rest)
                .map(|(head, fields)| StructPattern { head, fields }),
        )
        .map(Pattern::Struct)
        .parse(state)
    }
}

// A `let`'s binder: [`parse_pattern`], with a struct pattern committed once `Name {` is read. Nothing but a pattern follows `let`, so the brace discriminates it and an unclosed one is reported as itself rather than as the signature the plain binder `Name` would have opened. A lambda's parameters, and the definition sugar's, share the prefix with a struct literal a term may hold there — `(Name { x = 1 })`, `f(Name { x = 1 })` — and go on backtracking.
pub fn parse_let_binder<'a, D: Grammar>(state: ParserState<'a>) -> Parsed<'a, Pattern<D>> {
    production(
        A_PATTERN,
        refuse_sort_binder
            .or(struct_pattern::<D>(true))
            .or(parse_pattern::<D>),
    )
    .parse(state)
}

/// What a pattern is called where one was expected and none began.
const A_PATTERN: &str = "a pattern";

// A binder pattern at `let`, lambda-parameter, and function-definition-sugar-parameter position (see `Pattern`): a plain name, a tuple pattern, a struct pattern, or a parenthesized pattern (pure grouping, mirroring `parse_parens`). Struct and tuple forms are tried before the bare-name case — not after, as a plain identifier prefix (e.g. `Point` in `Point { z, w = ww }`) would otherwise be consumed by the binder case before the disambiguating `{`/`,`/`=` is ever seen, exactly like `parse_struct_lit` is tried before a bare name at the term level.
pub fn parse_pattern<'a, D: Grammar>(state: ParserState<'a>) -> Parsed<'a, Pattern<D>> {
    recurse(|| memoize(parse_pattern_inner::<D>).parse(state))
}

fn parse_pattern_inner<'a, D: Grammar>(state: ParserState<'a>) -> Parsed<'a, Pattern<D>> {
    parse_struct_pattern::<D>
        .or(parse_tuple_pattern::<D>)
        .or(parse_literal("(")
            .and_keep(parse_pattern::<D>)
            .and_drop(parse_literal(")")))
        .or(parse_ctor_pattern::<D>)
        .or(parse_slot::<D>.map(Pattern::from))
        .parse(state)
}

// A constructor binder pattern `tag(p, …)`, [`parse_ctor_match_pattern`]'s shape over binder patterns, each payload under its mark. Tried before the bare name its tag would otherwise be read as, and never committed: a definition sugar's head, `f(x: T)`, shares the prefix, and a `let` tells the two apart only at the `=>` a function's body follows ([`super::expr`]'s `parse_let_member`). A payload under `use` is no pattern, and fails here for the forms sharing the prefix to report. A word that can be no name is refused as the tag and left uncommitted as well, since `(match (x) | …)` is a term.
fn parse_ctor_pattern<'a, D: Grammar>(state: ParserState<'a>) -> Parsed<'a, Pattern<D>> {
    let argument = |state: ParserState<'a>| {
        parse_mark
            .flat_map(|plicity| match plicity {
                Plicity::Witness => fail(PATTERN_TAKES_NO_USE[0]).boxed(),
                Plicity::Explicit | Plicity::Implicit => parse_pattern::<D>
                    .map(move |pattern| (plicity, pattern.into()))
                    .boxed(),
            })
            .parse(state)
    };

    sugar::<D, _>(
        refuse_unnameable(TAG_HAS_A_NAME, parse_literal("("))
            .and_keep(parse_label)
            .and_drop(parse_literal("("))
            .and(sep_by0_trailing(argument, || parse_literal(",")))
            .and_drop(parse_literal(")"))
            .map(|(tag, args)| VariantPattern { tag, args }),
    )
    .map(Pattern::Variant)
    .parse(state)
}

// A match-arm field: `label = pattern` or a bare positional pattern — the `MatchPattern` counterpart of `parse_pattern_field`.
pub fn parse_match_pattern_field<'a, D: Grammar>(
    state: ParserState<'a>,
) -> Parsed<'a, MatchPatternField<D>> {
    parse_pattern_field_prefix
        .and(parse_match_pattern::<D>)
        .map(|(label, value)| MatchPatternField {
            label: Some(label),
            value: value.into(),
        })
        .or(parse_match_pattern::<D>.map(|value| MatchPatternField {
            label: None,
            value: value.into(),
        }))
        .parse(state)
}

// A tuple match pattern `(p1, p2, …)` / `(label = p, …)`, or `()` — the `MatchPattern` counterpart of `parse_tuple_pattern`.
pub fn parse_tuple_match_pattern<'a, D: Grammar>(
    state: ParserState<'a>,
) -> Parsed<'a, MatchPattern<D>> {
    sugar::<D, _>(
        parse_literal("(")
            .and_keep(parse_match_pattern_field::<D>)
            .and_drop(parse_literal(","))
            .and(sep_by0_trailing(parse_match_pattern_field::<D>, || {
                parse_literal(",")
            }))
            .map(|(first, rest)| iter::once(first).chain(rest).collect::<Vec<_>>())
            .or(parse_literal("(").map(|_| Vec::new()))
            .and_drop(parse_literal(")")),
    )
    .map(MatchPattern::Tuple)
    .parse(state)
}

// A struct match pattern `Name { x, y, … }` / `Name { label = p, @hidden = p, … }` — the `MatchPattern` counterpart of `parse_struct_pattern`, mirroring struct literals rather than the positional constructor-call shape (structs have field labels; inductive constructors don't — see `MatchPattern`).
pub fn parse_struct_match_pattern<'a, D: Grammar>(
    state: ParserState<'a>,
) -> Parsed<'a, MatchPattern<D>> {
    // Each field under the mark it is written under, a hidden one under `@`. Nothing but a pattern is read in an arm, so `use` is refused by its rule where it stands, as a constructor pattern's is.
    let field = || {
        mark()
            .and(parse_mark)
            .flat_map(|(start, plicity)| match plicity {
                Plicity::Explicit | Plicity::Implicit => parse_match_pattern_field::<D>
                    .map(move |field| (plicity, field))
                    .boxed(),
                Plicity::Witness => commit(fail_from(&start, PATTERN_TAKES_NO_USE)).boxed(),
            })
    };

    sugar::<D, _>(
        parse_name
            .and_drop(parse_literal("{"))
            .and(sep_by0_trailing(field, || parse_literal(",")))
            .and_drop(parse_literal("}"))
            .map(|(head, fields)| StructMatchPattern { head, fields }),
    )
    .map(MatchPattern::Struct)
    .parse(state)
}

// A constructor match pattern `tag(p, …)` — `nil()` for the nullary case. The `(` immediately after the tag is the commit point, distinguishing it from a bare name. Each argument is itself a full `MatchPattern`, so a constructor's payload can nest arbitrarily (`some(some(x))`, `pair(some(x), y)`, …). Each argument retains its plicity: a payload slot the constructor declared `@` must be matched `@name`. `use` is refused where it stands — a payload is plain or `@`, and no pattern or term begins with the word, so nothing else could be meant.
pub fn parse_ctor_arg<'a, D: Grammar>(state: ParserState<'a>) -> Parsed<'a, (Plicity, Nested<D>)> {
    mark()
        .and(parse_mark)
        .flat_map(|(start, plicity)| match plicity {
            Plicity::Witness => commit(fail_from(&start, PATTERN_TAKES_NO_USE)).boxed(),
            Plicity::Explicit | Plicity::Implicit => parse_nested::<D>
                .map(move |pattern| (plicity, pattern))
                .boxed(),
        })
        .parse(state)
}

// What stands where a pattern nests in another, a payload or a run's element: in a program any pattern, a binder or `_` held as the slot it is, and in Curios/Core a slot alone, which is all Core holds there.
fn parse_nested<'a, D: Grammar>(state: ParserState<'a>) -> Parsed<'a, Nested<D>> {
    sugar::<D, _>(parse_match_pattern::<D>.map(Child::from))
        .map(Nested::of)
        .or(parse_slot::<D>.map(Nested::Slot))
        .parse(state)
}

pub fn parse_ctor_match_pattern<'a, D: Grammar>(
    state: ParserState<'a>,
) -> Parsed<'a, MatchPattern<D>> {
    commit(refuse_unnameable(TAG_HAS_A_NAME, parse_literal("(")))
        .and_keep(parse_label)
        .and_drop(parse_literal("("))
        .and(sep_by0_trailing(parse_ctor_arg::<D>, || parse_literal(",")))
        .and_drop(parse_literal(")"))
        .map(|(tag, args): (Label, Vec<(Plicity, Nested<D>)>)| MatchPattern::Variant { tag, args })
        .parse(state)
}

// A sort's word standing alone where an arm or a `let` binds, refused at the word: a binder of it binds what nothing reads ([`unbindable`]). Tried first, ahead of the forms that read the word as a head and would say what they wanted past it, where the binder alternative, last, declines the word at its start. The word is only looked at until it is one, so any other fails at the choice point; and one a path, a structure's fields or a constructor's arguments follow is left to those forms.
fn refuse_sort_binder<'a, T: 'a>(state: ParserState<'a>) -> Parsed<'a, T> {
    look_ahead(parse_word_raw)
        .flat_map(|word| {
            let sort = Keyword::read(word).map(Keyword::standing) == Some(Standing::Sort);
            match unbindable(word).filter(|_| sort) {
                Some(why) => mark()
                    .and_drop(parse_word_raw)
                    .and_drop(not_ahead("/"))
                    .and_drop(parse_whitespace)
                    .and_drop(not_ahead("{"))
                    .and_drop(not_ahead("("))
                    .flat_map(move |start| commit(fail_from(&start, why)))
                    .boxed(),
                None => fail("expected: a sort's word standing alone").boxed(),
            }
        })
        .parse(state)
}

// A match pattern written with a qualified head, refused by name.
//
// A constructor pattern names its constructor *bare*: the tag is resolved against the scrutinee's type rather than looked up, so the namespace is never spelled. Left to fall through, `Option/some(n)` parsed `Option` as a `Binder` and the arm then expected a `=>` at the `/` — with a `=>` plainly written four columns along.
//
// **Tried first, and guarded by the one form that may carry a path.** A struct head *is* a path (`parse_struct_match_pattern`, kept as written for the lowering to resolve), so `not_ahead` hands `Name/Sub { … }` back; nothing else in this grammar begins with one, since `parse_qualified_name` rejects a single segment and so never reaches the `Binder` case. First is what spares the arm every other reading of a head that names no pattern.
//
// The refusal commits, which is what carries it out of the arm instead of leaving the vaguer complaint of whatever the text falls through to. A bind guard's pattern stands after its `let`, where nothing but a pattern is read, so there is no reading to take the commitment back for.
pub fn parse_qualified_match_pattern<'a, D: Grammar>(
    state: ParserState<'a>,
) -> Parsed<'a, MatchPattern<D>> {
    placed(parse_qualified_name)
        .and_drop(not_ahead("{"))
        .flat_map(|(span, name)| {
            commit(fail_at(
                &span,
                vec![
                    "a pattern names a constructor without its path".to_string(),
                    format!("write `{}` rather than `{}`", name.last(), name.join()),
                ],
            ))
        })
        .parse(state)
}

// A nested `Bool` leaf: `true` or `false`. Tried before the binder that ends `parse_match_pattern_inner`, which refuses a reserved word.
pub fn parse_bool_match_pattern<'a, D: Grammar>(
    state: ParserState<'a>,
) -> Parsed<'a, MatchPattern<D>> {
    parse_keyword(Keyword::False)
        .map(|()| MatchPattern::Bool(false))
        .or(parse_keyword(Keyword::True).map(|()| MatchPattern::Bool(true)))
        .parse(state)
}

// The `pred + step` leaf of a `Nat` match-arm pattern. Tried after the constructor pattern and before the generic `Binder` fallback in `parse_match_pattern`: it shares a leading identifier with both, so `Binder` would otherwise silently swallow every `name + 2` input before this ever gets a chance to commit. A space is required on each side of `+` (mirroring `parse_infix_op`'s own space-sensitivity, via the same `preceded_by_space`/`require_space` intrinsics and a `take_exact` operator token that doesn't itself eat trailing whitespace), so a glued `pred+1` is no successor pattern, and neither is a step of none; `refuse_misread_successor` refuses each by name.
pub fn parse_nat_succ_match_pattern<'a, D: Grammar>(
    state: ParserState<'a>,
) -> Parsed<'a, MatchPattern<D>> {
    parse_slot::<D>
        .and_drop(preceded_by_space)
        .and_drop(take_exact("+"))
        .and_drop(require_space)
        .and(parse_step)
        .map(
            |(predecessor, step): (Slot<D>, NatLiteral)| MatchPattern::Successor {
                predecessor,
                step,
            },
        )
        .parse(state)
}

// The step a successor pattern takes: a numeral of one or more, read whole, so `10` is a step of ten and not a step of one before a stray `0`.
fn parse_step<'a>(state: ParserState<'a>) -> Parsed<'a, NatLiteral> {
    parse_nat_digits
        .and_then(|step| match step.0.is_zero() {
            true => Err("a successor pattern takes a step of one or more"),
            false => Ok(step),
        })
        .parse(state)
}

// What a successor pattern's step is written in: a numeral's digits, its radix prefix and an underscore, which no numeral holds.
fn is_step_char(char: char) -> bool {
    char.is_ascii_alphanumeric() || char == '_'
}

// A label and a `+` that make no successor pattern, refused by what failed rather than read as the binder `p` with `+…` left over for the arm grammar to report as the token it did not expect: a side of the `+` without its blank, which reads `p+1` as the binder `p` and the literal `+1`, a step of none, which is the binder `p` itself, or a step that is no numeral. Tried after the spaced successor form, and before the binder the label would otherwise become; the `+` is consumed so the refusal is past the choice point, the caret underlining the spacing from the label's end or the step itself.
fn refuse_misread_successor<'a, D: Grammar>(state: ParserState<'a>) -> Parsed<'a, MatchPattern<D>> {
    parse_slot::<D>
        .and_drop(look_ahead(take_while(is_blank).and(take_exact("+"))))
        .and_keep(mark)
        .flat_map(|start| {
            // Whether a blank stands before the `+` is read off the text behind it, since the label takes the blanks after it.
            take_while(is_blank)
                .and_keep(preceded_by_space().map(|()| true).or(pure(false)))
                .and_drop(take_exact("+"))
                .and(take_while(is_blank))
                .and(mark)
                .and(look_ahead(parse_nat_digits.map(Some).or(pure(None))))
                .and_drop(take_while(is_step_char))
                .flat_map(move |(((spaced, after), step), numeral)| {
                    match (!spaced || after.is_empty(), numeral) {
                        (true, _) => commit(fail_from(
                            &start,
                            &[
                                "a successor pattern has whitespace around its `+`, as in `p + 1`",
                                "`p+1` is the binder `p` followed by the literal `+1`",
                            ],
                        ))
                        .boxed(),
                        // A spaced step the successor form did not take failed past it, where that refusal stands.
                        (false, Some(NatLiteral(value, _))) if !value.is_zero() => {
                            fail("a successor pattern takes a step of one or more").boxed()
                        }
                        (false, Some(_)) => commit(fail_from(
                            &step,
                            &[
                                "a successor pattern takes a step of one or more, as in `p + 2`",
                                "`p + 0` is the binder `p`",
                            ],
                        ))
                        .boxed(),
                        (false, None) => commit(fail_from(
                            &step,
                            &["a successor pattern's step is a numeral, as in `p + 2`"],
                        ))
                        .boxed(),
                    }
                })
        })
        .parse(state)
}

// A character literal leaf: a dispatch case at `Char`, `Nat` or `Byte`, as the scrutinee's type says.
pub fn parse_char_match_pattern<'a, D: Grammar>(
    state: ParserState<'a>,
) -> Parsed<'a, MatchPattern<D>> {
    sugar::<D, _>(parse_quoted_char.and_drop(parse_whitespace))
        .map(MatchPattern::Char)
        .parse(state)
}

// A string literal leaf, one line or a block, kept in the spelling it was written in: a `Str` taken apart by its bytes.
pub fn parse_str_match_pattern<'a, D: Grammar>(
    state: ParserState<'a>,
) -> Parsed<'a, MatchPattern<D>> {
    sugar::<D, _>(parse_block_str.or(parse_line_str))
        .map(MatchPattern::Str)
        .parse(state)
}

// A numeral leaf: the numeral a term writes, its sign and its radix included, which the matrix compiler realizes at its column's type as the term is realized at its expected one. A floating-point literal is refused by what it is, with the guard that tests it: a pattern tests a value's identity, which tells `+0.0` from `-0.0` and one NaN from another, where `==` does neither. Read only where a sign or a digit leads, so text no numeral begins, a run's `..` among it, fails here at its start and keeps its own refusal; a float is read whole and refused where it starts, so a payload written as one is no constructor's list gone wrong.
fn parse_numeral_match_pattern<'a, D: Grammar>(
    state: ParserState<'a>,
) -> Parsed<'a, MatchPattern<D>> {
    look_ahead(take_n(1))
        .flat_map(|lead: &str| {
            match lead.starts_with(|char: char| char.is_ascii_digit() || char == '-' || char == '+')
            {
                true => pure(()).boxed(),
                false => fail("a numeral begins with a sign or a digit").boxed(),
            }
        })
        .and_keep(mark())
        .and(parse_number::<D>)
        .flat_map(|(start, literal)| match &*literal {
            Subterm::NumLit(numeral) => pure(MatchPattern::Numeral(numeral.clone())).boxed(),
            _ => commit(fail_from(
                &start,
                &[
                    "a floating-point literal is no pattern",
                    "bind the value and test it in a guard: `| x, x == 0.5 => …`",
                    "`==` compares as IEEE does",
                    "a NaN is equal to nothing",
                ],
            ))
            .boxed(),
        })
        .parse(state)
}

// A run, the literal that builds a sequence: `[]`, `[a, b]` or `[a, b, ..rest]` after `open`, `[` for a list and `0x[` for a packed sequence, each element a pattern and an open run's rest, after one element at least, a binder. Nothing but a run follows its bracket, so it commits there, and once `..` is read only a binder can follow: what fails inside is reported where it stands.
fn parse_run<'a, D: Grammar>(open: &'static str) -> impl Parser<'a, Elements<D>> {
    move |state: ParserState<'a>| {
        parse_literal(open)
            .and_keep(commit(
                // Entries first: where neither reads, the one reported is the element a run begins with.
                parse_run_entries::<D>
                    .and_drop(parse_literal("]"))
                    .or(parse_literal("]").map(|()| Elements::Closed(Vec::new()))),
            ))
            .parse(state)
    }
}

// A nonempty run's entries: its elements, then its rest where it is open, and one trailing comma.
fn parse_run_entries<'a, D: Grammar>(state: ParserState<'a>) -> Parsed<'a, Elements<D>> {
    parse_nested::<D>
        .and(many0(|| parse_literal(",").and_keep(parse_nested::<D>)))
        .and(
            parse_literal(",")
                .and_drop(parse_literal(".."))
                .and_keep(commit(parse_slot::<D>))
                .map(Some)
                .or(pure(None)),
        )
        .and_drop(parse_literal(",").or(pure(())))
        .map(|((first, then), rest)| match rest {
            Some(rest) => Elements::Open { first, then, rest },
            None => Elements::Closed(iter::once(first).chain(then).collect()),
        })
        .parse(state)
}

// A run over a list.
pub fn parse_list_match_pattern<'a, D: Grammar>(
    state: ParserState<'a>,
) -> Parsed<'a, MatchPattern<D>> {
    parse_run::<D>("[").map(MatchPattern::List).parse(state)
}

// A run over a packed sequence, its bracket `0x[` glued as a packed literal's is.
pub fn parse_bytes_match_pattern<'a, D: Grammar>(
    state: ParserState<'a>,
) -> Parsed<'a, MatchPattern<D>> {
    parse_run::<D>("0x[").map(MatchPattern::Bytes).parse(state)
}

// A match-arm pattern: a plain binder, an inductive constructor applied to (possibly nested) sub-patterns, a tuple pattern, a struct pattern, a literal leaf — a `Bool`, a character, a string or a numeral — a successor, or a `List`/`Bytes` run — see `MatchPattern`. Struct and constructor forms are tried before the bare-name case for the same reason `parse_pattern` tries `Struct`/`Tuple` first: a plain identifier prefix (`Point` in `Point { z, w = ww }`, `some` in `some(x)`) would otherwise be consumed by the binder case before the disambiguating `{`/`(` is ever seen. The literal leaves are tried before `Tuple` (none of their prefixes — `[`, `0x[`, a sign, a digit, `true`/`false` — overlap `Tuple`'s `(`) and, for the successor leaf (`parse_nat_succ_match_pattern`) specifically, before `Binder` (see its own doc comment). A run owns what follows its bracket. A qualified head is refused ahead of all of them, for the reason `parse_qualified_match_pattern` states.
pub fn parse_match_pattern<'a, D: Grammar>(state: ParserState<'a>) -> Parsed<'a, MatchPattern<D>> {
    recurse(|| memoize(parse_match_pattern_inner::<D>).parse(state))
}

fn parse_match_pattern_inner<'a, D: Grammar>(
    state: ParserState<'a>,
) -> Parsed<'a, MatchPattern<D>> {
    production(
        A_PATTERN,
        refuse_sort_binder
            .or(parse_qualified_match_pattern::<D>)
            .or(parse_bytes_match_pattern::<D>)
            .or(parse_struct_match_pattern::<D>)
            .or(parse_ctor_match_pattern::<D>)
            .or(parse_bool_match_pattern::<D>)
            .or(parse_char_match_pattern::<D>)
            .or(parse_str_match_pattern::<D>)
            .or(parse_numeral_match_pattern::<D>)
            .or(D::parse_pattern_form)
            .or(parse_nat_succ_match_pattern::<D>)
            .or(parse_list_match_pattern::<D>)
            .or(parse_tuple_match_pattern::<D>)
            .or(parse_literal("(")
                .and_keep(parse_match_pattern::<D>)
                .and_drop(parse_literal(")")))
            .or(refuse_misread_successor::<D>)
            .or(parse_slot::<D>.map(MatchPattern::from)),
    )
    .parse(state)
}

// The `: type` after a binder, which a program may leave out.
fn parse_annotation<'a, D: Grammar>(state: ParserState<'a>) -> Parsed<'a, D::Stated<Term<D>>> {
    omissible::<D, _>(parse_literal(":").and_keep(parse_term::<D>)).parse(state)
}

// A binder under `plicity` with its annotation, where its list's separator follows. One written with none is read and reported where the dialect states each: a program's is read by the first form, its annotation left out.
fn parse_typed_binder<'a, B: 'a, D: Grammar>(
    bound: impl Parser<'a, B> + Copy + 'a,
    start: Mark,
    plicity: Plicity,
) -> impl Parser<'a, Read<(Plicity, B, D::Stated<Term<D>>)>> {
    move |state: ParserState<'a>| {
        let stated = start.clone();
        bound
            .and(parse_annotation::<D>)
            .and_drop(member_ends)
            .map(move |(binder, annotation)| Ok((plicity, binder, annotation)))
            .or(bound
                .and_drop(member_ends)
                .flat_map(move |_| refused(&stated, BINDER_STATES_ITS_TYPE)))
            .parse(state)
    }
}

// What a member is where the site binds, under each mark: `use _`, the member's place; after `@`, a binder with an optional annotation, a type in its place being read and reported; and with no mark the binder as `bound` reads it, a term no binder reads, a word that begins with a digit among them, being read and reported. A report is held, and raised only where the list is seen to be parameters, so the list is still read as a call's or a parenthesized term's where it is one. Shared by a lambda's parameters and the definition sugar's, which differ only in what a binder is.
fn parse_bound_member<'a, B: 'a, D: Grammar>(
    bound: impl Parser<'a, B> + Copy + 'a,
    wildcard: fn() -> B,
) -> impl Parser<'a, Read<(Plicity, B, D::Stated<Term<D>>)>> {
    move |state: ParserState<'a>| {
        mark()
            .and(parse_mark)
            .flat_map(move |(start, plicity)| match plicity {
                // A witness binder Curios/Core writes is the variable its body reads it by, over its domain.
                Plicity::Witness if D::NAMES_WITNESSES => {
                    parse_typed_binder::<_, D>(bound, start, Plicity::Witness).boxed()
                }
                Plicity::Witness => parse_leave::<D>
                    .and(parse_place::<D>(start))
                    .map(move |(leave, read)| {
                        read.map(|()| (Plicity::Witness, wildcard(), D::omitted(leave)))
                    })
                    .boxed(),
                Plicity::Implicit => {
                    parse_typed_binder::<_, D>(bound, start.clone(), Plicity::Implicit)
                        .or(parse_unreadable_binder::<_, D>.and_drop(member_ends))
                        .or(parse_term::<D>
                            .flat_map(move |_| refused(&start, BINDER_FOLLOWS_IMPLICIT)))
                        .boxed()
                }
                // A binder its list's separator follows; a word that begins with a digit, likewise; any other term the separator follows, read only to be reported; and last the binder alone, so a list that cannot go on past it says so where it stops.
                Plicity::Explicit => {
                    parse_typed_binder::<_, D>(bound, start.clone(), Plicity::Explicit)
                        .or(parse_numbered_binder::<_, D>.and_drop(member_ends))
                        .or(parse_unreadable_binder::<_, D>.and_drop(member_ends))
                        // Uncommitted: a refusal the term's own forms commit to — a call's list that does not close — is no refusal of the list it stands in, which a tuple's or a call's reading may still take.
                        .or(uncommit(parse_term::<D>)
                            .and_drop(member_ends)
                            .flat_map(move |_| refused(&start, PARAMETER_IS_A_PATTERN)))
                        .or(bound
                            .and(parse_annotation::<D>)
                            .map(|(binder, annotation)| {
                                Ok((Plicity::Explicit, binder, annotation))
                            }))
                        .boxed()
                }
            })
            .parse(state)
    }
}

// A word that begins with a digit where a member binds, read with the annotation after it and reported: no name begins with one. A parenthesized number is a term until an arrow follows it, so the report is held as every refused member's is.
pub fn parse_numbered_binder<'a, T: 'a, D: Grammar>(state: ParserState<'a>) -> Parsed<'a, Read<T>> {
    mark()
        .and(parse_word_raw.and_then(|word| match begins_a_name(word) {
            true => Err("expected: a word that begins with a digit"),
            false => Ok(word),
        }))
        .flat_map(|(start, word)| refusal(&start, digit_led(word)))
        .and_drop(parse_whitespace)
        .and_drop(parse_annotation::<D>)
        .map(Err)
        .parse(state)
}

// A reserved word or a sort where a member binds with its type, read with the annotation and reported, as a numbered one is ([`parse_numbered_binder`]): the binder alternative refuses the word without committing, so that a term may still begin with it, and the member written as its type alone would otherwise be tried in its place and fail at the `:`. Without a `:` after it the word may be the member's type, which that refusal names.
pub fn parse_unreadable_binder<'a, T: 'a, D: Grammar>(
    state: ParserState<'a>,
) -> Parsed<'a, Read<T>> {
    D::parse_fields
        .and_keep(mark())
        .and(
            parse_word_raw
                .and(
                    look_ahead(parse_whitespace.and(parse_literal(":")))
                        .map(|_| true)
                        .or(pure(false)),
                )
                .and_then(|(word, annotated)| match (unbindable(word), annotated) {
                    (Some(why), true) => Ok(why),
                    (Some(why), false) => Err(why),
                    (None, _) => Err("expected: a word no term can read".to_string()),
                }),
        )
        .flat_map(|(start, why)| refusal(&start, why))
        .and_drop(parse_whitespace)
        .and_drop(parse_annotation::<D>)
        .map(Err)
        .parse(state)
}

// A lambda parameter with an optional domain annotation and a binder pattern, which the definition sugar `label(params) => value` of a tuple, a structure and a witness reads too (`parse_tuple_field_prefix`), since the sugar lowers to a lambda. It retains its mark — `@name`, or `use _` — so a hidden-binder field type (`pure : (@A, x) -> M(A)`) can be implemented as `pure(@A, x) => …` rather than losing the mark. The annotation may be left out, and when present parses as an arbitrary term and stops at the closing `)` (mirrors `parse_func_type_param`).
pub fn parse_func_pattern_param<'a, D: Grammar>(
    state: ParserState<'a>,
) -> Parsed<'a, Read<FuncParam<D>>> {
    parse_bound_member::<_, D>(parse_pattern::<D>, || Pattern::Wildcard(Blank::default()))
        .map(|read| {
            read.map(|(plicity, pattern, annotation)| FuncParam {
                plicity,
                pattern,
                annotation,
            })
        })
        .parse(state)
}
