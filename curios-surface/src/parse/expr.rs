use {
    super::{
        A_TERM_HOLDS_NO_EQUALS, AN_ARGUMENT_HAS_NO_NAME, DEFINITION_NAMES_ITS_MEMBERS, Grammar,
        PARAMETERS_SHARE_ONE_LIST, Read, member_ends, members, parse_caller_sort, parse_func,
        parse_func_pattern_param, parse_func_type, parse_intrinsic, parse_keyword, parse_label,
        parse_leave, parse_let_binder, parse_literal, parse_mark, parse_match, parse_name,
        parse_numbered_binder, parse_parens, parse_pattern, parse_premise, parse_prop,
        parse_qualified_name, parse_slot, parse_struct_lit, parse_terminator, parse_tuple,
        parse_tuple_type, parse_type, parse_unreadable_binder, parse_usize_raw,
        parse_written_word_raw, path_beside, refuse_braced_parameter, refuse_equals, refuse_word,
        refused, reserved_keyword, sugar, token_beside,
    },
    crate::{
        Apply, Argument, DefSignature, Dialect, Field, Func, FuncSignature, FuncSugarParam, Infix,
        Let, LetBinding, LetSignature, Name, Pattern, Proj, Subterm, Term, Tuple,
        parse_identifier_raw, parse_whitespace,
    },
    curios_common::{
        InfixOp, Keyword, Plicity, Span, Standing, is_identifier_char, is_identifier_start,
        is_reserved, recurse,
    },
    curios_parse::{
        Parsed, Parser, ParserState, Stated, ahead, commit, decline_at, fail, fail_at, fail_from,
        is_blank, look_ahead, many0, many1, mark, memoize, miss, not_ahead, obtained, placed,
        preceded_by_space, production, pure, sep_by0_trailing, spanned, standing, tagging,
        take_exact, take_n, take_while, trivia, uncommit, unseen,
    },
    std::mem,
};

/// What refuses a declared function whose parameters no result follows.
const A_DEFINITION_STATES_ITS_RESULT: &[&str] = &[
    "a definition with parameters states its result before its body",
    "write `def double(n: Nat) -> Nat => …`",
];

/// What refuses a local function whose parameters no arrow follows, as in `let double(n: Nat) = …`. It may leave its result out, so none is asked for.
const A_LOCAL_FUNCTION_FOLLOWS_ITS_ARROW: &[&str] = &[
    "the body of a local function follows `=>`",
    "write `let double(n: Nat) => …`, its result stated or left out",
];

// One `let` statement: `let pattern (: T)? = e;`.
fn parse_let_binding<'a, D: Grammar>(state: ParserState<'a>) -> Parsed<'a, LetBinding<D>> {
    parse_keyword(Keyword::Let)
        .and_keep(parse_let_member::<D>)
        .and_drop(refuse_equals::<D>(A_TERM_HOLDS_NO_EQUALS))
        .and_drop(parse_terminator("a `let`"))
        .and_drop(parse_whitespace)
        .map(|(binder, signature)| LetBinding { binder, signature })
        .parse(state)
}

// One member of a definition telescope (`def`, `let`, `satisfy`): `use Concept(args)`, which has no binder and joins the witness scope, or under `@` or no mark a binder pattern with its type. A plain or `@` member written as its type alone is read and reported: a parameter the body cannot name is an annotation forgotten far more often than a parameter meant, and `_: T` says the second on purpose — a bound the body uses as a fact and never by name is `@_: T`.
//
// A type commits once its `:` or its `use` is read: every other reading of the text has the same type there, or none, and fails at the same mistake, so it is the declaration's own and the item loop resumes past it.
pub fn parse_func_sugar_param<'a, D: Grammar>(
    state: ParserState<'a>,
) -> Parsed<'a, Read<FuncSugarParam<D>>> {
    mark()
        .and(parse_mark)
        .flat_map(|(start, plicity)| match plicity {
            Plicity::Witness => commit(parse_premise(start))
                .map(|read| read.map(FuncSugarParam::Premise))
                .boxed(),
            Plicity::Explicit | Plicity::Implicit => parse_pattern::<D>
                .and_drop(parse_literal(":"))
                .and(commit(parse_term::<D>))
                .map(move |(binder, type_)| {
                    Ok(FuncSugarParam::Bound {
                        implicit: plicity == Plicity::Implicit,
                        binder,
                        type_,
                    })
                })
                .or(parse_numbered_binder::<_, D>.and_drop(member_ends))
                .or(parse_unreadable_binder::<_, D>.and_drop(member_ends))
                // Its type alone, or its binder alone where that is a pattern no term is, as `_` and `some(_)` are: whichever the list can go on after, since a term may be read off the front of a pattern.
                .or(uncommit(parse_term::<D>)
                    .map(|_| ())
                    .and_drop(member_ends)
                    .or(parse_pattern::<D>.map(|_| ()).and_drop(member_ends))
                    // The list goes on after neither: it stops there, and says why.
                    .or(parse_term::<D>.map(|_| ()))
                    .or(parse_pattern::<D>.map(|_| ()))
                    .flat_map(move |()| refused(&start, DEFINITION_NAMES_ITS_MEMBERS)))
                .boxed(),
        })
        .parse(state)
}

// The function-definition sugar `(p : T, ...) -> R => body`, a declaration's or a local `let`'s. `arrowless` refuses parameters no `->` follows.
fn parse_func_signature<'a, D: Grammar>(
    arrowless: &'static [&'static str],
) -> impl Parser<'a, DefSignature<D>> {
    move |state: ParserState<'a>| {
        sugar::<D, _>(
            parse_literal("(")
                .and_keep(sep_by0_trailing(parse_func_sugar_param, || {
                    parse_literal(",")
                }))
                .and_drop(parse_literal(")"))
                .and_drop(parse_literal("->").map_err(arrowless))
                // Past the arrow this is the definition sugar, so a member it refuses is its own to report.
                .flat_map(members)
                .and(parse_result_type::<D>.and_drop(parse_literal("=>")))
                .and(parse_body::<D>)
                .map(|((params, output), body)| FuncSignature {
                    params,
                    output,
                    body,
                }),
        )
        .map(DefSignature::Func)
        .parse(state)
    }
}

/// What a declaration states past its name, its type among it: the function sugar, or `: T = body`.
///
/// `= body` with no type is refused by the rule rather than by the token: both forms fail at the `=` without consuming it, so the report would be the sugar's, which expects a `(`: it names one of the two tokens that would have served and reads as a demand for a parameter list. The `=` is consumed before the failure so this arm is the furthest and wins [`Parser::or`]'s tie-break, and read raw so the caret underlines the `=` alone.
pub fn parse_def_signature<'a, D: Grammar>(state: ParserState<'a>) -> Parsed<'a, DefSignature<D>> {
    parse_func_signature(A_DEFINITION_STATES_ITS_RESULT)
        .or(parse_literal(":")
            .and_keep(parse_term::<D>)
            .and_drop(parse_literal("="))
            .and(parse_body::<D>)
            .map(|(type_, body)| DefSignature::Name { type_, body }))
        .or(mark().and_drop(take_exact("=")).flat_map(|start| {
            fail_from(
                &start,
                &[
                    "this definition states no type",
                    "a `def` states its own, `: T = …` or `(params) -> T => …`",
                    "only a `let` may leave its type out",
                ],
            )
        }))
        .parse(state)
}

// A local function read as a lambda reads, `(n) => body` or `(n: T) => body`: a parameter's type optional. One stating every type has already been read as the definition sugar, so this one leaves some type to its body or its uses, as a lambda does.
fn parse_local_lambda<'a, D: Grammar>(state: ParserState<'a>) -> Parsed<'a, LetSignature<D>> {
    sugar::<D, _>(
        parse_literal("(")
            .and_keep(sep_by0_trailing(parse_func_pattern_param, || {
                parse_literal(",")
            }))
            .and_drop(parse_literal(")"))
            .and_drop(parse_literal("=>"))
            // Past the arrow this is the lambda reading, so a member it refuses is its own to report. Before it the text may yet be a definition's, whose members this one refuses.
            .flat_map(members)
            .and(parse_body::<D>)
            .map(|(params, body)| Func { params, body }),
    )
    .map(LetSignature::Lambda)
    .parse(state)
}

// A local value past its pattern: `: T = value`, or `= value` with its type left out.
fn parse_value_signature<'a, D: Grammar>(state: ParserState<'a>) -> Parsed<'a, LetSignature<D>> {
    parse_literal(":")
        .and_keep(parse_term::<D>)
        .and_drop(parse_literal("="))
        .and(parse_term::<D>)
        .map(|(type_, body)| LetSignature::Stated(DefSignature::Name { type_, body }))
        .or(sugar::<D, _>(parse_literal("=").and_keep(parse_term::<D>)).map(LetSignature::Value))
        .parse(state)
}

/// A definition or a local binding whose name is followed by none of what may follow one, refused at the token that stands there, under the name that was read: a word read for the name, as `mut` is in `let mut b = 1;`, is then seen to be it. Tried at the name once no reading goes on, and told over them, each of which wants one token of those due. A bracket that opens parameters elsewhere is refused by where they stand here.
///
/// It declines what may follow the name, whose own reader says what broke past it, and a `/`, which goes on with a path.
///
/// **What it declares is said only where a bracket follows**, which opens the parameters of the name before it. Past anything else the name read may be the wrong word, as `mut` is, and what a broken item is known to declare is all it is taken to: a use of `b` would be told as a second mistake.
///
/// `due` is what may follow the name there, as the refusal words it.
pub fn refuse_past_a_name<'a, T: 'a, D: Grammar>(due: &'static str) -> impl Parser<'a, T> {
    move |state: ParserState<'a>| {
        parse_leave::<D>
            .and_keep(parse_label)
            .and(ahead())
            .flat_map(|(name, rest)| {
                let token = standing(rest);
                if token.starts_with(['(', ':', '=', '/']) || name.as_str() == "_" {
                    return fail("expected: a token no name goes on with").boxed();
                }

                let owed = vec![
                    format!("obtained: {}", obtained(rest)),
                    format!("expected: {due}, after the name `{name}`"),
                ];
                let declares = matches!(token, "{" | "[" | "<");
                let refused =
                    spanned(take_n(token.chars().count())).flat_map(|(at, token)| match token {
                        "{" => parse_whitespace
                            .and_keep(refuse_braced_parameter::<D>)
                            .and_keep(fail_at(&at, owed))
                            .boxed(),
                        "[" | "<" => fail_at(&at, PARAMETERS_SHARE_ONE_LIST).boxed(),
                        _ => fail_at(&at, owed).boxed(),
                    });

                tagging(declares.then(|| name.to_string()), refused).boxed()
            })
            .parse(state)
    }
}

// A local `let`'s first member: a name and a function, or a pattern and the plain form, whose type may be omitted. The two share the prefix `name(…)`, a function's parameters or a constructor's payloads, and are told apart at the `=>` a function's body follows, which never follows a pattern: `let f() -> Nat => …` and `let f(n) => …` define `f`, and `let refl() = p;` holds `p` to the case `refl`.
fn parse_let_member<'a, D: Grammar>(
    state: ParserState<'a>,
) -> Parsed<'a, (Pattern<D>, LetSignature<D>)> {
    parse_slot::<D>
        .map(Pattern::from)
        .and(
            parse_func_signature(A_LOCAL_FUNCTION_FOLLOWS_ITS_ARROW)
                .map(LetSignature::Stated)
                .or(parse_local_lambda),
        )
        .or(parse_let_binder::<D>.and(parse_value_signature))
        .or(refuse_past_a_name::<_, D>(
            "`:` and a type, `(` and parameters, or `=` and a value",
        ))
        .parse(state)
}

/// Why a term follows a `let`, said where none does.
const A_BODY_ENDS_IN_A_TERM: &str =
    "a body and a program's final term end in a term, never in a `let`";

/// What a `let` is, said where a declaration may have been meant.
const A_LET_DECLARES_NOTHING: [&str; 2] = [
    "a `let` outside a declaration opens the program's final term",
    "if that `let` was meant as a declaration, write it `def`",
];

/// What refuses `head`, a word that begins a declaration, where a term is due.
fn begins_a_declaration(head: &str) -> Vec<String> {
    let mut said = vec![
        format!("`{head}` begins a declaration, not a term"),
        "what stands above it still needs a term to end in".to_string(),
    ];
    said.extend(A_LET_DECLARES_NOTHING.map(str::to_string));

    said
}

/// What closes or parts a form, and so begins no term.
const CLOSES_OR_PARTS: [char; 6] = [')', ']', '}', ',', ';', '|'];

// Where the `let`s above owe a term and what they stand in ends: told as any missing term is, and then why one is due. At the end of the text, by which word a declaration is written too, since a file of `let`s is one that meant to declare.
fn refuse_ended_on_a_let<'a>(state: ParserState<'a>) -> Parsed<'a, ()> {
    ahead()
        .flat_map(|rest| {
            let ends = rest.is_empty()
                || rest.starts_with(CLOSES_OR_PARTS)
                || Keyword::read(standing(rest)) == Some(Keyword::End);
            if !ends {
                return pure(()).boxed();
            }

            let mut said = vec![
                format!("obtained: {}", obtained(rest)),
                format!("expected: {A_TERM}"),
                A_BODY_ENDS_IN_A_TERM.to_string(),
            ];
            if rest.is_empty() {
                said.extend(A_LET_DECLARES_NOTHING.map(str::to_string));
            }
            fail(said).boxed()
        })
        .parse(state)
}

// Where the `let`s above owe a term, a word that heads an item and is a name elsewhere, with the name or the path of what it declares beside it on its line: no term goes on so, and what stands there is a declaration below a `let`, told as one whose word is reserved is. Asked here alone, since the two side by side are anywhere else a call written without its parentheses.
fn refuse_item_past_a_let<'a>(state: ParserState<'a>) -> Parsed<'a, ()> {
    look_ahead(spanned(take_while(is_identifier_char)).and(ahead()))
        .flat_map(|((at, head), rest)| {
            let beside = token_beside(rest);
            let named = beside.starts_with(is_identifier_start) && !is_reserved(beside);

            match Keyword::read(head) {
                Some(word)
                    if word.standing() == Standing::ItemHead && (named || path_beside(rest)) =>
                {
                    decline_at(&at, begins_a_declaration(head)).boxed()
                }
                _ => pure(()).boxed(),
            }
        })
        .parse(state)
}

// `let x = e; tail` / `let x : T = e; tail` / `let (x, y) = e; tail` / `let f(p : T, …) -> R => …; tail`. The binder accepts a tuple/struct pattern (see `Pattern`), desugaring at lowering into a fresh binder plus a projection-`let` chain.
//
// `many1` parses the whole run of `let` statements in a loop, then the tail once, and they become a single flat `Let` block — one node for the whole run, not a right-nested chain — so nothing downstream (clone, lowering) recurses once per binding. The block is placed whole, from its first `let` to where its tail's text ends.
pub fn parse_let<'a, D: Grammar>(state: ParserState<'a>) -> Parsed<'a, Term<D>> {
    // With room to recurse: a member's body opens a chain again, through no memoized nonterminal.
    recurse(|| {
        placed(
            many1(|| parse_let_binding)
                .and_drop(refuse_ended_on_a_let)
                .and_drop(refuse_item_past_a_let)
                .and(parse_open_body::<D>),
        )
        .map(|(span, (bindings, tail))| {
            Term::from(Subterm::Let(Let { bindings, tail })).with_span(span)
        })
        .parse(state)
    })
}

// A glued `.index`/`.label` projection, consuming no whitespace: what [`parse_proj_suffix`] reads before the blank after it.
pub fn parse_proj_suffix_raw<'a, D: Dialect>(state: ParserState<'a>) -> Parsed<'a, Field<D>> {
    take_exact(".")
        .and_drop(commit(refuse_word(
            |word| is_reserved(word).then(|| Stated::from(reserved_keyword(word))),
            pure(()),
        )))
        .and_keep(
            parse_usize_raw
                .map(Field::Index)
                .or(sugar::<D, _>(parse_written_word_raw).map(Field::Label))
                .map_err("expected: a field index or label after `.`"),
        )
        .parse(state)
}

pub fn parse_proj_suffix<'a, D: Dialect>(state: ParserState<'a>) -> Parsed<'a, Field<D>> {
    parse_proj_suffix_raw
        .and_drop(parse_whitespace)
        .parse(state)
}

pub enum Suffix<D: Dialect> {
    Proj(Field<D>),
    Apply(Vec<Argument<D>>),
    Bang(D::Leave),
}

// A call-site argument under its mark: `use <term>` fills a witness slot, `@<term>` an implicit slot, a plain term an explicit slot. Neither mark can begin a plain-argument term. Under a mark `_` holds the slot's place; a plain slot is always written.
pub fn parse_apply_argument<'a, D: Grammar>(state: ParserState<'a>) -> Parsed<'a, Argument<D>> {
    parse_mark
        .flat_map(|plicity| match plicity {
            Plicity::Explicit => parse_term::<D>
                .map(move |term| Argument { term, plicity })
                .boxed(),
            Plicity::Implicit | Plicity::Witness => parse_held_or_term
                .map(move |term| Argument { term, plicity })
                .boxed(),
        })
        .and_drop(refuse_equals::<D>(AN_ARGUMENT_HAS_NO_NAME))
        .parse(state)
}

// A held place: a `_` that begins no longer name, read where a mark has opened a hidden member's place.
pub fn parse_held<'a, D: Grammar>(state: ParserState<'a>) -> Parsed<'a, Term<D>> {
    parse_leave::<D>
        .and(spanned(parse_identifier_raw.and_then(
            |word: &str| match word {
                "_" => Ok(()),
                _ => Err("a held place is `_`"),
            },
        )))
        .map(|(leave, (span, ()))| Term::from(Subterm::Held(D::sugar(leave, ()))).with_span(span))
        .and_drop(parse_whitespace)
        .parse(state)
}

/// What a hidden slot takes under its mark: `_`, which holds its place, or a term.
pub fn parse_held_or_term<'a, D: Grammar>(state: ParserState<'a>) -> Parsed<'a, Term<D>> {
    production(A_TERM, parse_held.or(parse_term::<D>)).parse(state)
}

pub fn parse_suffix<'a, D: Grammar>(state: ParserState<'a>) -> Parsed<'a, Suffix<D>> {
    parse_proj_suffix
        .map(Suffix::Proj)
        .or(parse_literal("(")
            .and_keep(sep_by0_trailing(parse_apply_argument, || {
                parse_literal(",")
            }))
            .and_drop(parse_literal(")"))
            .map(Suffix::Apply))
        // A postfix `!` — but not the `!=` operator, whose `!` would otherwise be eaten here as a bang, stranding the `=`.
        .or(parse_leave::<D>
            .and_drop(not_ahead("!="))
            .and_drop(take_exact("!"))
            .and_drop(parse_whitespace)
            .map(Suffix::Bang))
        .parse(state)
}

/// Folds a postfix chain onto its head, one node per suffix. Every intermediate node takes the span from the head's start to its own suffix's end — `acts.0` inside `acts.0!`, `f(x)` inside `f(x).1` — so an error at a node in the middle of a chain reports there rather than at the nearest spanned ancestor, which for a hoisted action is the outermost `!` of its region. A head without a span (a bare name) leaves the chain's own nodes unspanned, and the caller's `with_span` over the whole chain covers those.
pub fn apply_suffixes<D: Dialect>(head: Term<D>, suffixes: Vec<(Span, Suffix<D>)>) -> Term<D> {
    suffixes
        .into_iter()
        .fold(head, |head, (suffix_span, suffix)| {
            let span = head
                .span()
                .map(|start| Span::new(start.source.clone(), start.start, suffix_span.end));
            let node: Term<D> = match suffix {
                Suffix::Proj(field) => Subterm::Proj(Proj { head, field }).into(),
                Suffix::Apply(arguments) => Subterm::Apply(Apply { head, arguments }).into(),
                Suffix::Bang(leave) => Subterm::Bang(D::sugar(leave, head)).into(),
            };
            match span {
                Some(span) => node.with_span(span),
                None => node,
            }
        })
}

pub fn parse_empty_tuple<'a, D: Grammar>(state: ParserState<'a>) -> Parsed<'a, Term<D>> {
    parse_literal("(")
        .and_keep(parse_literal(")"))
        .map(|_| Subterm::Tuple(Tuple { fields: vec![] }))
        .map(Into::into)
        .parse(state)
}

/// The term `parser` reads, stamped with its place ([`placed`]), as every place a term is stamped with is taken — the wrapper's, a postfix chain's and a `let` block's alike. Every atom parser consumes the whitespace after it, so a span built from where the parse stopped would run on to the next operator or delimiter, and a caret underline the blanks after an operand; the same run, comment included, would be what the `?` oracle, the language server and the test runner's body slice read. The formatter, which needs the far end — a comment past a separator is paid onto its line by the term that reaches it — recovers it from the source text in `print_term` rather than from the place.
pub fn with_span<'a, D: Grammar>(parser: impl Parser<'a, Term<D>>) -> impl Parser<'a, Term<D>> {
    move |state: ParserState<'a>| {
        placed(parser)
            .map(|(span, term)| term.with_span(span))
            .parse(state)
    }
}

/// Whether `name` is `_` alone, which holds a binder's place, and after a mark an argument's, and is no term.
pub fn is_place(name: &Name) -> bool {
    name.is_single() && name.head() == "_"
}

// A name read as a term: any but `_`.
fn parse_term_name<'a>(state: ParserState<'a>) -> Parsed<'a, Name> {
    parse_name
        .and_then(|name| match is_place(&name) {
            true => Err("`_` is no term"),
            false => Ok(name),
        })
        .parse(state)
}

pub fn parse_goal<'a, D: Grammar>(state: ParserState<'a>) -> Parsed<'a, Term<D>> {
    // `?` is not an identifier character, so a plain literal suffices — no token-aware matching needed. (`_` remains the match wildcard.) A written `?` is a *goal* — reported at zonk — never a silent `Subterm::Hole`, which only desugars mint.
    parse_leave::<D>
        .and_drop(parse_literal("?"))
        .map(|leave| Subterm::Goal(D::sugar(leave, ())).into())
        .parse(state)
}

pub fn parse_atomic_term<'a, D: Grammar>(state: ParserState<'a>) -> Parsed<'a, Term<D>> {
    // With room to recurse: every nesting of the grammar re-enters one of its memoized nonterminals.
    recurse(|| memoize(parse_atomic_term_inner::<D>).parse(state))
}

pub fn parse_atomic_term_inner<'a, D: Grammar>(state: ParserState<'a>) -> Parsed<'a, Term<D>> {
    // The head is spanned on its own, and each suffix with its own extent, so `apply_suffixes` can span every node of the chain; the outer `with_span` still covers the whole chain, innermost-wins. A `match` is a head because `end` closes it: nothing after one can be read as part of it, so an operator, a call, a projection or a `!` may follow one bare.
    with_span(
        with_span(
            D::parse_atom
                .or(parse_goal)
                .or(parse_match)
                .or(parse_struct_lit)
                .or(parse_qualified_name.map(|n| Subterm::Name(n).into()))
                .or(parse_type)
                .or(parse_prop)
                .or(parse_caller_sort)
                .or(parse_intrinsic)
                .or(parse_tuple_type)
                .or(parse_empty_tuple)
                .or(parse_tuple)
                .or(parse_parens)
                .or(parse_term_name.map(|n| Subterm::Name(n).into())),
        )
        .and(many0(|| placed(parse_suffix)))
        .map(|(head, suffixes): (Term<D>, _)| apply_suffixes(head, suffixes)),
    )
    .parse(state)
}

// The fixed set of overloaded infix operators, recognised by maximal munch (two-character symbols before their one-character prefixes).
pub fn parse_infix_symbol<'a>(state: ParserState<'a>) -> Parsed<'a, InfixOp> {
    fn symbol<'a>(text: &'static str, op: InfixOp) -> impl Parser<'a, InfixOp> {
        move |state: ParserState<'a>| take_exact(text).map(move |()| op).parse(state)
    }

    symbol("==", InfixOp::Eql)
        .or(symbol("!=", InfixOp::Neq))
        .or(symbol("<=", InfixOp::Le))
        .or(symbol(">=", InfixOp::Ge))
        .or(symbol("&&", InfixOp::And))
        .or(symbol("||", InfixOp::Or))
        .or(symbol("+", InfixOp::Add))
        .or(symbol("-", InfixOp::Sub))
        .or(symbol("*", InfixOp::Mul))
        .or(symbol("/", InfixOp::Div))
        .or(symbol("%", InfixOp::Rem))
        .or(symbol("<", InfixOp::Lt))
        .or(symbol(">", InfixOp::Gt))
        .parse(state)
}

// Operator precedence: higher binds tighter. Which way a chain of one operator nests is [`nests_right`]'s to say. The printer consumes both, reinserting exactly the parentheses the climb would need to reparse its output.
pub fn op_precedence(op: InfixOp) -> u8 {
    match op {
        InfixOp::Or => 1,
        InfixOp::And => 2,
        InfixOp::Eql | InfixOp::Neq | InfixOp::Lt | InfixOp::Gt | InfixOp::Le | InfixOp::Ge => 3,
        InfixOp::Add | InfixOp::Sub => 4,
        InfixOp::Mul | InfixOp::Div | InfixOp::Rem => 5,
    }
}

/// Whether a chain of `op` nests to the right, `a && b && c` as `a && (b && c)`: `&&` and `||`, whose left side alone may settle the whole ([`InfixOp::settled_by`]), so that what stands after one is what is left to decide. Every other operator nests to the left. Each of the two has its precedence to itself, so no chain mixes the ways.
pub fn nests_right(op: InfixOp) -> bool {
    op.settled_by().is_some()
}

// At least one whitespace character (then any further whitespace/comments). The trailing-space requirement is what distinguishes the operator `-` in `a - 42` from the glued sign of the literal `-42`.
pub fn require_space<'a>(state: ParserState<'a>) -> Parsed<'a, ()> {
    trivia(take_while(is_blank))
        .flat_map(|spaces| match spaces.is_empty() {
            true => fail("expected: whitespace after the operator").boxed(),
            false => pure(()).boxed(),
        })
        .and_drop(parse_whitespace)
        .parse(state)
}

// Declines where the token ahead only begins as an operator does: the arrow `->`, a documentation block's `---`, and the `/` of an absolute path. Read as an operator it would want its blank inside that token, a character into text that is right.
fn begins_an_operator<'a>(state: ParserState<'a>) -> Parsed<'a, ()> {
    ahead()
        .and_then(|rest: &str| {
            let opens_a_path = rest
                .strip_prefix('/')
                .is_some_and(|path| path.starts_with(is_identifier_char));

            match opens_a_path || rest.starts_with("->") || rest.starts_with("---") {
                true => Err("expected: an infix operator"),
                false => Ok(()),
            }
        })
        .parse(state)
}

// Fails for want of a term where what stands right after an operator closes or parts a form, or nothing does: the operand is what is missing there, and not the blank before one.
fn operand_follows<'a>(state: ParserState<'a>) -> Parsed<'a, ()> {
    ahead()
        .flat_map(
            |rest| match rest.is_empty() || rest.starts_with(CLOSES_OR_PARTS) {
                true => miss(A_TERM).boxed(),
                false => pure(()).boxed(),
            },
        )
        .parse(state)
}

// An infix operator with a space on each side, consumed without its operands.
pub fn parse_infix_op<'a>(state: ParserState<'a>) -> Parsed<'a, InfixOp> {
    preceded_by_space()
        .and_drop(begins_an_operator)
        .and_keep(parse_infix_symbol)
        .and_drop(operand_follows)
        .and_drop(require_space)
        .parse(state)
}

// Precedence-climbing over applied atoms: parse a left operand, then fold in every following operator whose precedence is at least `min_prec`. The right operand of an operator at precedence `p` is parsed at `p + 1`, so a chain of one operator is read flat, and [`nested`] nests it.
pub fn parse_infix_expr<'a, D: Grammar>(min_prec: u8) -> impl Parser<'a, Term<D>> {
    move |state: ParserState<'a>| {
        parse_operand
            .flat_map(move |left| parse_infix_rest(left, min_prec))
            .parse(state)
    }
}

/// What a term is called where one was expected and none began.
pub const A_TERM: &str = "a term";

/// What an infix operator takes: an applied atom, or a form only the dialect writes.
fn parse_operand<'a, D: Grammar>(state: ParserState<'a>) -> Parsed<'a, Term<D>> {
    production(A_TERM, D::parse_form.or(parse_atomic_term)).parse(state)
}

pub fn parse_infix_rest<'a, D: Grammar>(left: Term<D>, min_prec: u8) -> impl Parser<'a, Term<D>> {
    move |state: ParserState<'a>| // One `many0` loop per precedence level, folded by move. Recursing once per operator and deep-cloning the accumulated left spine at every link would cost an N-operator chain N native frame nests and O(N²) cloned nodes — the per-element-recursion class the flat `let` block in `parse_let` avoids. Native depth is bounded by the precedence table's height (each `parse_infix_expr(precedence + 1)` descends one level), never by chain length, and the left operand is cloned zero times.
    many0(move || {
        parse_leave::<D>
            .and(parse_infix_op.and_then(move |op| match op_precedence(op) {
                // Binds looser than the caller's level, so it is left for an enclosing `parse_infix_rest` to consume.
                precedence if precedence < min_prec => {
                    Err("operator below current precedence level")
                }
                precedence => Ok((op, precedence)),
            }))
            .flat_map(move |(leave, (op, precedence))| {
                parse_infix_expr(precedence + 1).map(move |right| (leave, op, right))
            })
    })
    .and_drop(refuse_asymmetric_operator)
    .map(move |pairs| nested(left, pairs)).parse(state)
}

/// `first` and the operators after it, each with its operand, in the order they are written and none binding tighter than the one before it: folded from the left, a run of an operator that nests to the right ([`nests_right`]) from its last operand.
fn nested<D: Grammar>(first: Term<D>, rest: Vec<(D::Leave, InfixOp, Term<D>)>) -> Term<D> {
    let mut rest = rest.into_iter().peekable();
    let mut left = first;
    while let Some((leave, op, right)) = rest.next() {
        left = match nests_right(op) {
            false => operation(leave, op, left, right),
            true => {
                let mut run = vec![(leave, left)];
                let mut last = right;
                while let Some((leave, _, right)) = rest.next_if(|(_, next, _)| *next == op) {
                    run.push((leave, mem::replace(&mut last, right)));
                }

                run.into_iter().rfold(last, |right, (leave, left)| {
                    operation(leave, op, left, right)
                })
            }
        };
    }

    left
}

/// `left op right`, spanned from its left operand's start to its right operand's end, as `apply_suffixes` spans a chain's nodes: an operation that is another's operand, `10 / x` in `10 / x > 1`, otherwise carries no span of its own, and an error at it — its operator's bound — is reported at the declaration it stands in.
fn operation<D: Grammar>(leave: D::Leave, op: InfixOp, left: Term<D>, right: Term<D>) -> Term<D> {
    let span = left
        .span()
        .zip(right.span())
        .map(|(start, end)| Span::new(start.source.clone(), start.start, end.end));
    let node: Term<D> = Subterm::Infix(D::sugar(leave, Infix { op, left, right })).into();

    match span {
        Some(span) => node.with_span(span),
        None => node,
    }
}

// What begins an operand, as far as this probe needs to tell one from punctuation: a name, a literal, a bracket, a plicity mark. `->`, `--` and `<-` all fail it, so a term followed by one keeps its own report.
fn starts_operand(char: char) -> bool {
    is_identifier_char(char) || matches!(char, '(' | '[' | '{' | '"' | '\'' | '@' | '/')
}

// An infix symbol glued to an operand on either side is refused by the rule, once the loop above has ended. `parse_infix_op` wants each blank by its own words, which say neither how the operator is written nor what the glued symbol reads as, and where the blank missing is the one before the symbol the enclosing form's words are told in their place, a `;` where the `/` of `a/ 2` stands. Probed without consuming, so a symbol spaced on both sides is left for the loop or an enclosing level; only the refusal consumes, reading the symbol raw so the caret underlines it alone and the failure is past the choice point.
fn refuse_asymmetric_operator<'a>(state: ParserState<'a>) -> Parsed<'a, ()> {
    // The term's own parser has consumed the whitespace after it, so the probe stands at the symbol and asks the byte before it, as `parse_infix_op` does.
    look_ahead(
        preceded_by_space()
            .map(|()| true)
            .or(pure(false))
            .and(mark)
            .and(parse_infix_symbol)
            .and(look_ahead(take_while(|char: char| !is_blank(char)))),
    )
    .map(Some)
    .or(pure(None))
    .flat_map(|probed| {
        let Some((((spaced_before, start), op), after)) = probed else {
            return pure(()).boxed();
        };
        let spaced_after = after.is_empty();
        // A character its reader cannot see where the blank belongs: the operator reads as spaced and is not, so the refusal stands at the character and names it.
        if after.chars().next().is_some_and(unseen) {
            return take_exact(op.symbol())
                .and_keep(fail("expected: whitespace after the operator"))
                .boxed();
        }
        let glued_to_operand = after.chars().next().is_some_and(starts_operand);
        // `a /std/print(1)` is a term followed by an absolute path — what a missing `end` looks like — so a `/` opening one is left to the enclosing form, which names the keyword it wanted.
        let opens_a_path = op == InfixOp::Div && spaced_before && !spaced_after;
        match (
            spaced_before && spaced_after || opens_a_path,
            spaced_after || glued_to_operand,
        ) {
            (false, true) => take_exact(op.symbol())
                .and_keep(fail_from(
                    &start,
                    vec![
                        format!(
                            "an infix operator takes whitespace on both sides, `a {} b`",
                            op.symbol()
                        ),
                        format!("`{}` glued to an operand is not one", op.symbol()),
                        "`a/b` is a path and `-1` a signed literal".to_string(),
                    ],
                ))
                .boxed(),
            _ => pure(()).boxed(),
        }
    })
    .parse(state)
}

/// What refuses a term that begins on the line another has just ended on.
const TERMS_SIDE_BY_SIDE: &[&str] = &[
    "two terms stand side by side with nothing that joins them",
    "a call is written `f(a, b)`, with its arguments in one list",
    "an operator takes whitespace on both sides",
];

// Two terms on one line with nothing between them are no form: a call fills a parenthesized list, a path is whitespace-free and an operator is spaced on both sides. What another language writes by juxtaposition — `add 1 2`, `return x`, `if c then a` — therefore has no reading, and the enclosing form would report the token it wanted where the second term stands, a `;`. Probed once a whole term has been read: where what follows on the same line begins a term — a name, a literal, a list — the refusal is this one, with its caret on that term's first character.
//
// **Committed, because nothing else can be meant.** Two terms side by side are no form wherever they stand, so no alternative has a better reading to offer; and left recoverable, the refusal is dropped wherever a term is one of a list — an argument, a tuple's field — whose closer then complains where the first term began.
//
// **What is left alone.** A term on a later line is a sequence, which the enclosing form words: the `;` an item owes, a program's end. A `/` opening an absolute path is what a missing `end` looks like, which the enclosing form names as [`refuse_asymmetric_operator`] leaves it to. A `(` never reaches here, being a call's own list wherever it stands, and a sign glued to a literal is that probe's too.
//
pub fn refuse_juxtaposed_term<'a, D: Grammar>(state: ParserState<'a>) -> Parsed<'a, ()> {
    // A zero-width span: the term's own parser has consumed the whitespace after it, so the probe stands where the next token begins and reads back what was skipped.
    spanned(pure(()))
        .flat_map(|(here, ())| {
            let text = &here.source.text();
            let before = &text[..here.start];
            let skipped = &before[before.trim_end_matches(is_blank).len()..];
            let rest = &text[here.start..];
            let word_length = rest
                .chars()
                .take_while(|char| is_identifier_char(*char))
                .map(char::len_utf8)
                .sum::<usize>();
            // What begins a term, told by the token that stands there and by no parse of it: a term read ahead would raise its own committed refusals — a call's unclosed list — in the place of this one.
            let begins_a_term = match &rest[..word_length] {
                "" => rest
                    .chars()
                    .next()
                    .is_some_and(|char| matches!(char, '[' | '"' | '\'')),
                word => match Keyword::read(word) {
                    Some(keyword) => {
                        keyword.standing() != Standing::Reserved
                            || matches!(keyword, Keyword::True | Keyword::False | Keyword::Match)
                    }
                    None => true,
                },
            };
            if !begins_a_term || skipped.contains('\n') {
                return pure(()).boxed();
            }

            let refusal = TERMS_SIDE_BY_SIDE
                .iter()
                .map(|fact| fact.to_string())
                .collect::<Vec<_>>();
            mark()
                .and_drop(take_n(1))
                .flat_map(move |start| commit(fail_from(&start, refusal.clone())))
                .boxed()
        })
        .parse(state)
}

// Only the nonterminals that overlapping alternatives re-probe at the same offset are memoized — this one, `parse_atomic_term`, `parse_pattern` and `parse_match_pattern` — and that is enough to keep parsing linear. The two patterns qualify because each has its own `(...)`-grouping alternative and is re-probed by every caller that speculatively tries a lambda/match-arm shape (`parse_func`'s parameter list, `parse_ctor_match_pattern`'s argument list, …) — without them, a run of nested parens is exponential: each candidate caller re-walks the whole remaining nesting fresh.
pub fn parse_term<'a, D: Grammar>(state: ParserState<'a>) -> Parsed<'a, Term<D>> {
    recurse(|| memoize(parse_term_inner::<D>).parse(state))
}

/// A body: a `let` chain, or a term. What a function's, a lambda's, an arm's, a test's and a top-level value's definition closes with, a program's final term and a chain's own tail; every other position reads a term, which in a program opens with no `let`, so a value is never a chain and a value that sequences is a function.
///
/// A `=` past one is refused where it stands. A lambda's body and a chain's tail are read by [`parse_open_body`], which leaves it to whoever reads the whole.
pub fn parse_body<'a, D: Grammar>(state: ParserState<'a>) -> Parsed<'a, Term<D>> {
    parse_open_body::<D>
        .and_drop(refuse_equals::<D>(A_TERM_HOLDS_NO_EQUALS))
        .parse(state)
}

/// [`parse_body`] with nothing said of what follows it: a lambda ends where its body does and may be an annotation, whose bind's `=` stands next.
pub fn parse_open_body<'a, D: Grammar>(state: ParserState<'a>) -> Parsed<'a, Term<D>> {
    // A body that opens with `let` is a chain and nothing else, so the chain owns the diagnosis. The look ahead decides without failing, so a body that opens with no `let` is diagnosed by the term grammar alone.
    look_ahead(parse_keyword(Keyword::Let))
        .map(|()| true)
        .or(pure(false))
        .flat_map(|chain| match chain {
            true => commit(parse_let).boxed(),
            false => parse_term::<D>.boxed(),
        })
        .parse(state)
}

/// What refuses a `let` chain where a program reads a term.
const CHAIN_IS_A_BODY: &[&str] = &[
    "a `let` chain stands only as a body, never inside another term",
    "a body is what follows a `=>`, or a top-level value",
    "a program's final term is one too",
    "write this as a function, and call it here: `def name() -> T => …;`",
];

// A `let` where a program reads a term, refused by name at the word, and committed, since no other reading takes the word there.
fn refuse_chain<'a, D: Grammar>(state: ParserState<'a>) -> Parsed<'a, Term<D>> {
    look_ahead(parse_keyword(Keyword::Let))
        .and_keep(mark())
        .and_drop(take_exact(Keyword::Let.spelling()))
        .flat_map(|start| commit(fail_from(&start, CHAIN_IS_A_BODY)))
        .parse(state)
}

/// A term, with the probe for a second one on its line.
fn parse_term_inner<'a, D: Grammar>(state: ParserState<'a>) -> Parsed<'a, Term<D>> {
    with_span(
        refuse_declaration_head.and_keep(production(
            A_TERM,
            match D::CHAINS_ANYWHERE {
                true => parse_let.boxed(),
                false => refuse_chain.boxed(),
            }
            .or(parse_func_type)
            .or(parse_func)
            .or(parse_infix_expr(0).and_drop(refuse_juxtaposed_term::<D>)),
        )),
    )
    .parse(state)
}

/// A function's stated result, or a function type's: a term short of a lambda, since the `=>` past a result begins the function's body, so `-> (T) => …` reads its result as the type `(T)` and not as a lambda over `T`.
pub fn parse_result_type<'a, D: Grammar>(state: ParserState<'a>) -> Parsed<'a, Term<D>> {
    // With room to recurse: an arrow's result is read here and reads an arrow again, through no memoized nonterminal.
    recurse(|| {
        with_span(production(
            A_TERM,
            parse_func_type.or(parse_infix_expr(0).and_drop(refuse_juxtaposed_term::<D>)),
        ))
        .parse(state)
    })
}

/// The reserved words that begin a declaration and can never begin a term: what [`refuse_declaration_head`] refuses where a term is read, and what begins an item past a `;` on a broken item's own line ([`places_past`](crate::places_past)), written once for both.
pub const DECLARATION_HEADS: [Keyword; 7] = [
    Keyword::Mod,
    Keyword::Use,
    Keyword::Pub,
    Keyword::Def,
    Keyword::Induct,
    Keyword::Struct,
    Keyword::Foreign,
];

// The words of [`DECLARATION_HEADS`], refused ahead of the alternatives above, which would say that a term was expected and not why an item is refused there: a declaration written after the program's tail — after the `let` that opened it, above all — is the mistake. `end`, `concept`, `satisfy` and `test` stay out: the first may follow a term and the other three may begin one, and are asked of what is beside them where a `let` stands above ([`refuse_item_past_a_let`]). The word is declined where it stands and not read, so a list or a bracket it was written before the end of says that it is not closed.
fn refuse_declaration_head<'a>(state: ParserState<'a>) -> Parsed<'a, ()> {
    look_ahead(spanned(take_while(is_identifier_char)))
        .flat_map(|(at, head)| match Keyword::read(head) {
            Some(word) if DECLARATION_HEADS.contains(&word) => {
                decline_at(&at, begins_a_declaration(head)).boxed()
            }
            _ => pure(()).boxed(),
        })
        .parse(state)
}
