use {
    super::{
        A_TERM_HOLDS_NO_EQUALS, Grammar, members, parse_binds, parse_func_pattern_param,
        parse_infix_expr, parse_keyword, parse_literal, parse_match_pattern, parse_open_body,
        refuse_equals, sugar, with_span,
    },
    crate::{
        Alternative, Func, Guard, HeadlessArm, HeadlessMatch, Match, MatrixArm, Subterm, Term,
        parse_body, parse_term, parse_whitespace,
    },
    curios_common::Keyword,
    curios_parse::{
        Parsed, Parser, ParserState, closing, commit, fail_from, look_ahead, many0, mark, placed,
        pure, sep_by0_trailing, take_exact,
    },
};

pub fn parse_func<'a, D: Grammar>(state: ParserState<'a>) -> Parsed<'a, Term<D>> {
    parse_literal("(")
        .and_keep(sep_by0_trailing(parse_func_pattern_param, || {
            parse_literal(",")
        }))
        .and_drop(parse_literal(")"))
        .and_drop(parse_literal("=>"))
        // Past the arrow this is a lambda and nothing else, so a parameter it refuses and its body own the diagnosis: a refused parameter stands short of the arrow, where the list's other readings stop and would be told over it.
        .flat_map(members)
        .and(commit(parse_open_body::<D>))
        .map(|(params, body)| Subterm::Func(Func { params, body }).into())
        .parse(state)
}

// The head of a `match` past its keyword. It cannot run into the arms because `|` is not an infix operator (`parse_infix_symbol` has `||` but no bare `|`), so the head always terminates at the first `|`.
fn parse_match_head<'a, D: Grammar>(state: ParserState<'a>) -> Parsed<'a, Term<D>> {
    parse_term::<D>
        .and_drop(refuse_equals::<D>(A_TERM_HOLDS_NO_EQUALS))
        .parse(state)
}

// One of an arm's alternatives: a pattern, beside where it is written.
fn parse_alternative<'a, D: Grammar>(state: ParserState<'a>) -> Parsed<'a, Alternative<D>> {
    placed(parse_match_pattern::<D>)
        .map(|(span, pattern)| Alternative {
            pattern,
            span: Some(span),
        })
        .parse(state)
}

// An alternative after the first, a program's sugar: a term has no bare `|`, so past a pattern a bar can be nothing but another alternative, and what follows it must be one. Curios/Core writes none, so a bar there begins the next arm.
fn parse_later_alternative<'a, D: Grammar>(
    state: ParserState<'a>,
) -> Parsed<'a, D::Sugar<Alternative<D>>> {
    sugar::<D, _>(parse_literal("|").and_keep(commit(parse_alternative::<D>))).parse(state)
}

// A match-arm: `| pattern | … , guard … => body`, where each `pattern` may nest across constructors, tuples, and structs (see `MatchPattern`, `parse_match_pattern`). A bare binder arm is legal alone (equivalent to a `let`), a binder may stand beside a concrete pattern in any column, and a final bare `_` is the row that cannot fail. Arms have no priority order, so two may match one value only where the first is a case of the other, and the alternatives of one arm match no value in common (`curios-elab`'s matrix compiler). A comma past the alternatives can open nothing but a guard.
pub fn parse_induct_match_branch<'a, D: Grammar>(
    state: ParserState<'a>,
) -> Parsed<'a, MatrixArm<D>> {
    parse_literal("|")
        .and_keep(commit(
            parse_alternative::<D>
                .and(many0(parse_later_alternative::<D>))
                .and(many0(|| sugar::<D, _>(parse_later_guard::<D>)))
                .and_drop(parse_literal("=>"))
                .and(parse_body::<D>),
        ))
        .map(|(((first, others), guards), body)| MatrixArm {
            first,
            others,
            guards,
            body,
        })
        .parse(state)
}

// A guard's term: an operand, an infix chain and no wider, as an operator's operand is. The `=>` that ends an arm's guards would otherwise be read as a lambda's arrow wherever what precedes it can be a lambda's parameters — `(o, p) => x` — and a lambda or a function type stands in a guard in parentheses, as it does beside an operator.
fn parse_guard_term<'a, D: Grammar>(state: ParserState<'a>) -> Parsed<'a, Term<D>> {
    with_span(parse_infix_expr::<D>(0)).parse(state)
}

/// What refuses a guard's term that a `=` follows.
const A_GUARD_BINDS_AFTER_LET: &[&str] = &[
    "a guard's `=` binds only after `let`",
    "a bind guard is written `let pattern = term`",
    "a comparison is written `==`",
];

// A condition guard: a term. What follows it is the arm's to diagnose, as a missing `=>`, save a `=`.
fn parse_holds_guard<'a, D: Grammar>(state: ParserState<'a>) -> Parsed<'a, Guard<D>> {
    parse_guard_term::<D>
        .and_drop(refuse_equals::<D>(A_GUARD_BINDS_AFTER_LET))
        .map(Guard::Holds)
        .parse(state)
}

/// What refuses a bar after a bind guard's pattern.
const A_GUARD_BINDS_ONE_PATTERN: &[&str] = &[
    "a guard's `let` takes one pattern",
    "write an arm for each pattern",
];

// What follows a bind guard's pattern: nothing of this reader's, save a bar, which opens an alternative after an arm's pattern and nothing here. It is refused where it stands, and the refusal commits, since no reading of the text takes a bar there.
fn refuse_alternatives<'a>(state: ParserState<'a>) -> Parsed<'a, ()> {
    mark()
        .and_drop(take_exact("|"))
        .flat_map(|start| commit(fail_from(&start, A_GUARD_BINDS_ONE_PATTERN)))
        .or(pure(()))
        .parse(state)
}

// A bind guard `let pattern = value`, a bind from its `let` on, so the pattern grammar keeps its commitments: a pattern it refuses by name, a qualified constructor above all, is the diagnosis.
fn parse_bind_guard<'a, D: Grammar>(state: ParserState<'a>) -> Parsed<'a, Guard<D>> {
    parse_keyword(Keyword::Let)
        .and_keep(commit(
            parse_alternative::<D>
                .and_drop(refuse_alternatives)
                .and_drop(parse_binds)
                .and_drop(parse_whitespace)
                .and(parse_guard_term::<D>),
        ))
        .map(|(pattern, value)| Guard::Binds {
            pattern: Box::new(pattern),
            value,
        })
        .parse(state)
}

// One guard: a bind where a `let` opens it, and a condition otherwise. The look ahead decides without failing, so each is diagnosed by its own grammar alone, and a word that begins neither is told the term's refusal and not a missing `let`.
fn parse_guard<'a, D: Grammar>(state: ParserState<'a>) -> Parsed<'a, Guard<D>> {
    look_ahead(parse_keyword(Keyword::Let))
        .map(|()| true)
        .or(pure(false))
        .flat_map(|binds| match binds {
            true => parse_bind_guard::<D>.boxed(),
            false => parse_holds_guard::<D>.boxed(),
        })
        .parse(state)
}

// A guard after an arm's first, or after its patterns: opened by a comma, past which a guard must follow.
fn parse_later_guard<'a, D: Grammar>(state: ParserState<'a>) -> Parsed<'a, Guard<D>> {
    parse_literal(",")
        .and_keep(commit(parse_guard::<D>))
        .parse(state)
}

// An arm of a match with no head, `| guard, … => body`. Its first guard commits at nothing a default begins with, so the default's `| _ =>` — no `let`, and a `_`, which no term begins with — leaves the arms for `parse_headless_default`; past it the arm is a guarded arm and nothing else.
fn parse_headless_arm<'a, D: Grammar>(state: ParserState<'a>) -> Parsed<'a, HeadlessArm<D>> {
    parse_literal("|")
        .and_keep(parse_guard::<D>)
        .and(commit(
            many0(parse_later_guard::<D>)
                .and_drop(parse_literal("=>"))
                .and(parse_body::<D>),
        ))
        .map(|(first, (mut guards, body))| {
            guards.insert(0, first);
            HeadlessArm { guards, body }
        })
        .parse(state)
}

/// What refuses a match with no head that closes with no default arm.
const HEADLESS_MATCH_TAKES_A_DEFAULT: &[&str] = &[
    "a `match` with no head ends with a default arm",
    "it is taken where no arm above it holds",
    "write `| _ => …` before `end`",
];

// The default closing a match with no head, `| _ => body`: guards alone enumerate no shapes, so `_` is required, not optional.
//
// **An `end` here is a match with no head and no default.** The arms are read and the word that closes the form stands where the default does, so the rule is what is broken, and it is refused by name at that word, where a bare default would report the bar it wanted and a letter of `end`.
fn parse_headless_default<'a, D: Grammar>(state: ParserState<'a>) -> Parsed<'a, Term<D>> {
    look_ahead(parse_keyword(Keyword::End))
        .map(|()| true)
        .or(pure(false))
        .flat_map(|ended| match ended {
            true => mark()
                .and_drop(take_exact(Keyword::End.spelling()))
                .flat_map(|start| commit(fail_from(&start, HEADLESS_MATCH_TAKES_A_DEFAULT)))
                .boxed(),
            false => parse_literal("|")
                .and_keep(parse_literal("_"))
                .and_drop(parse_literal("=>"))
                .and_keep(parse_body::<D>)
                .boxed(),
        })
        .parse(state)
}

// A match with no head, between its keyword and its `end`, a program's sugar: guarded arms, then the default.
fn parse_headless_match<'a, D: Grammar>(state: ParserState<'a>) -> Parsed<'a, Term<D>> {
    sugar::<D, _>(
        many0(parse_headless_arm::<D>)
            .and(parse_headless_default::<D>)
            .map(|(arms, default)| HeadlessMatch { arms, default }),
    )
    .map(|headless| Subterm::HeadlessMatch(headless).into())
    .parse(state)
}

/// How a match is closed, told where its `end` is not there: the one missing may be an inner match's, whose arms the arms below it are then read as, and it is the outer one that is left open.
const MATCH_HAS_ITS_END: &str = "each `match` has its own `end`, which closes the last one open";

// A headed match, between its keyword and its `end`: the head, then the arms.
fn parse_headed_match<'a, D: Grammar>(state: ParserState<'a>) -> Parsed<'a, Term<D>> {
    parse_match_head::<D>
        .and(many0(parse_induct_match_branch::<D>))
        .map(|(head, arms)| Subterm::Match(Match { head, arms }).into())
        .parse(state)
}

// A `match` is the pattern matrix, headed or not. Every headed carrier form — `Bool`, `Nat` (induction *and* literal dispatch), `List`, `Bytes` — is just a matrix whose arm patterns are that carrier's leaves (see `parse_match_pattern`), compiled by `curios-elab`'s matrix compiler, and a match with no head is the matrix of no columns. A bar right after the keyword is what tells the two apart, since no head begins with one. Zero arms are legal under a head: under index inversion every impossible arm is silently omittable, and a scrutinee whose indices clash with *every* constructor's target eliminates with no arms at all.
pub fn parse_match<'a, D: Grammar>(state: ParserState<'a>) -> Parsed<'a, Term<D>> {
    placed(parse_keyword(Keyword::Match))
        .and(look_ahead(parse_literal("|")).map(|_| true).or(pure(false)))
        .flat_map(|((opened, ()), headless)| {
            let matched = match headless {
                true => parse_headless_match::<D>.boxed(),
                false => parse_headed_match::<D>.boxed(),
            };

            matched.and_drop(closing(
                opened,
                MATCH_HAS_ITS_END,
                parse_keyword(Keyword::End),
            ))
        })
        .parse(state)
}
