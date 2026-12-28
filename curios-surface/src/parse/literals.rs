use {
    super::{Grammar, line_end, parse_keyword, parse_literal, sugar},
    crate::{
        BytesSegment, CharLit, FltLit, ListEntry, Literal, NatLiteral, NumLit, Numeral,
        ProofLiteral, Radix, StrLit, Subterm, Term, Written, parse_term, parse_whitespace,
    },
    curios_common::{Keyword, Sign, Span, is_identifier_char},
    curios_num::{Floating, Integer, Natural},
    curios_parse::{
        Mark, Parsed, Parser, ParserState, ahead, commit, expecting, fail, fail_from, look_ahead,
        many0, mark, not_ahead, pure, sep_by0_trailing, spanned, take_exact, take_n, take_while,
    },
};

pub fn parse_type<'a, D: Grammar>(state: ParserState<'a>) -> Parsed<'a, Term<D>> {
    parse_keyword(Keyword::Type)
        .map(|()| Subterm::Type)
        .map(Into::into)
        .parse(state)
}

pub fn parse_prop<'a, D: Grammar>(state: ParserState<'a>) -> Parsed<'a, Term<D>> {
    parse_keyword(Keyword::Prop)
        .map(|()| Subterm::Prop)
        .map(Into::into)
        .parse(state)
}

pub fn parse_caller_sort<'a, D: Grammar>(state: ParserState<'a>) -> Parsed<'a, Term<D>> {
    parse_keyword(Keyword::Sort)
        .map(|()| Subterm::Sort)
        .map(Into::into)
        .parse(state)
}

/// What a `+` with no magnitude behind it is told.
const PLUS_LEADS_A_LITERAL: &str = "expected a numeral, `inf.0` or `nan.0` after the `+`";

/// What a `-` with no magnitude behind it is told: a negative numeral is past zero, since an integer has no negative zero ([`Numeral`]).
const MINUS_LEADS_A_LITERAL: &str =
    "expected a numeral past zero, `inf.0` or `nan.0` after the `-`";

/// What a decimal with an `e` and no number behind it is told.
const EXPONENT_IS_A_NUMBER: &str = "an exponent is digits, with or without a sign, as in `1.0e-5`";

/// What a decimal with nothing before its dot is told.
const NO_WHOLE_PART: &[&str] = &[
    "a floating-point literal has a digit before its `.`, as `0.5` does",
    "`.5` is not one",
];

// A numeric literal: an optional sign glued to its magnitude. The sign must touch the magnitude; `- 42` (spaced) is the subtraction operator, not a negative literal.
//
// The sign is read once, here, so what stands behind one is this production's to say. Read by each magnitude for itself, a sign that touched none failed three alternatives at one offset, and the report was the first one's word, `inf.0`.
pub fn parse_number<'a, D: Grammar>(state: ParserState<'a>) -> Parsed<'a, Term<D>> {
    let flt = |literal: FltLit| Term::from(Subterm::Literal(Literal::Flt(literal)));

    mark()
        .and(
            take_exact("-")
                .map(|()| Sign::Negative)
                .or(take_exact("+").map(|()| Sign::Positive))
                .or(pure(Sign::Unmarked)),
        )
        .flat_map(move |(start, sign)| {
            let finite = |start| {
                parse_decimal_flt(start, sign)
                    .map(flt)
                    .or(parse_num_lit(sign))
            };

            let leads = match sign {
                Sign::Unmarked => return finite(start).boxed(),
                Sign::Positive => PLUS_LEADS_A_LITERAL,
                Sign::Negative => MINUS_LEADS_A_LITERAL,
            };

            expecting(
                leads,
                parse_non_finite_flt(start.clone(), sign == Sign::Negative)
                    .map(FltLit::from)
                    .map(flt)
                    .or(finite(start)),
            )
            .boxed()
        })
        .parse(state)
}

// A polymorphic integer literal's magnitude (decimal, `0x`, or `0b`) under the sign it was written with: the natural it spells under none, and the integer under one. Under a `-` the magnitude is past zero, since an integer has no negative zero: a zero there declines where its digits begin, so `-0` is no numeral and the sign before it is told what it leads. Its concrete type (`Nat`/`Int`/`Flt`) is chosen by elaboration — a written sign rules out `Nat`.
fn parse_num_lit<'a, D: Grammar>(sign: Sign) -> impl Parser<'a, Term<D>> {
    move |state: ParserState<'a>| {
        look_ahead(parse_nat_digits)
            .flat_map(move |NatLiteral(magnitude, _)| {
                match sign == Sign::Negative && magnitude.is_zero() {
                    true => fail(MINUS_LEADS_A_LITERAL).boxed(),
                    false => pure(()).boxed(),
                }
            })
            .and_keep(parse_nat_digits)
            .map(move |NatLiteral(magnitude, radix)| {
                let value = match sign {
                    Sign::Unmarked => Numeral::Natural(magnitude),
                    Sign::Positive => Numeral::Integer(Integer::from(magnitude)),
                    Sign::Negative => Numeral::Integer(-Integer::from(magnitude)),
                };
                Subterm::NumLit(NumLit { value, radix })
            })
            .map(Into::into)
            .parse(state)
    }
}

// `5.` refused by the rule, rather than read as the numeral `5` — or the name `5`, since a digit is an identifier character — with a `.` left over for the enclosing form to report as the token it did not expect. A dot followed by a digit is a float literal; anything else after a numeral's dot is nothing the grammar spells. Tried before the float and the numeral, which would read the digits and succeed, and it covers the dot alone.
pub fn refuse_dangling_dot<'a, D: Grammar>(state: ParserState<'a>) -> Parsed<'a, Term<D>> {
    take_while(|char: char| char.is_ascii_digit())
        .flat_map(|digits| match digits.is_empty() {
            true => fail("expected: a numeral").boxed(),
            false => pure(()).boxed(),
        })
        .and_keep(mark)
        .and_drop(take_exact("."))
        .and_drop(not_ahead_digit)
        .flat_map(|start| {
            commit(fail_from(
                &start,
                &[
                    "a floating-point literal has a digit after its `.`, as `5.0` does",
                    "`5.` is not one",
                ],
            ))
        })
        .parse(state)
}

// Succeeds, consuming nothing, when the input does not go on with a digit.
fn not_ahead_digit<'a>(state: ParserState<'a>) -> Parsed<'a, ()> {
    look_ahead(take_while(|char: char| char.is_ascii_digit()))
        .flat_map(|digits| match digits.is_empty() {
            true => pure(()).boxed(),
            false => fail("a digit follows").boxed(),
        })
        .parse(state)
}

// A character literal, which stands for the one character it names at whichever carrier elaboration settles ([`ProofLiteral::Char`]).
pub fn parse_char_lit<'a, D: Grammar>(state: ParserState<'a>) -> Parsed<'a, Term<D>> {
    sugar::<D, _>(
        parse_quoted_char
            .and_drop(parse_whitespace)
            .map(ProofLiteral::Char),
    )
    .map(|literal| Subterm::ProofLiteral(literal).into())
    .parse(state)
}

pub fn parse_usize_raw<'a>(state: ParserState<'a>) -> Parsed<'a, usize> {
    take_while(|char: char| char.is_ascii_digit())
        .and_then(|digits| digits.parse::<usize>().map_err(|_| "expected: a count"))
        .parse(state)
}

// `tag` takes the digit count, so the written width rides along with the base — see [`Radix`].
pub fn parse_radix<'a>(
    prefix: &'static str,
    radix: u32,
    tag: fn(usize) -> Radix,
) -> impl Parser<'a, NatLiteral> {
    move |state: ParserState<'a>| {
        take_exact(prefix)
            .and_keep(
                take_while(move |char: char| char.is_digit(radix)).flat_map(move |digits| {
                    match Natural::parse_bytes(digits.as_bytes(), radix) {
                        Some(value) => pure(NatLiteral(value, tag(digits.len()))).boxed(),
                        None => {
                            fail(format!("expected: base-{radix} digits after `{prefix}`")).boxed()
                        }
                    }
                }),
            )
            .parse(state)
    }
}

pub fn parse_nat_digits<'a>(state: ParserState<'a>) -> Parsed<'a, NatLiteral> {
    parse_radix("0x", 16, Radix::Hex)
        .or(parse_radix("0b", 2, Radix::Bin))
        .or(
            take_while(|char: char| char.is_ascii_digit()).flat_map(|digits| {
                match Natural::parse_bytes(digits.as_bytes(), 10) {
                    Some(value) => pure(NatLiteral(value, Radix::Dec(digits.len()))).boxed(),
                    None => fail("expected: a natural number").boxed(),
                }
            }),
        )
        .and_drop(parse_whitespace)
        .parse(state)
}

/// What an infinity or a NaN that goes on past its `.0` is told.
const NON_FINITE_ENDS: &[&str] = &[
    "an infinity is `+inf.0` or `-inf.0`, and a NaN `+nan.0` or `-nan.0`",
    "nothing is glued after the `.0`",
];

/// `+inf.0`, `-inf.0`, `+nan.0` and `-nan.0`, past their sign: the values of `Flt` no decimal spells, in R7RS Scheme's spelling. `start` is where the literal began, its sign included. The sign is required, since `inf.0` bare is field `0` of a binder named `inf`, and nothing may be glued after the `.0`. `+nan.0` is the default quiet NaN and `-nan.0` the same with its sign set; any other NaN has no literal and is built from its bytes with `Flt/of_le_bytes`, which is how a report spells one.
fn parse_non_finite_flt<'a>(start: Mark, negative: bool) -> impl Parser<'a, Floating> {
    move |state: ParserState<'a>| {
        take_exact("inf.0")
            .map(|()| Floating::infinite(false))
            .or(take_exact("nan.0").map(|()| Floating::nan()))
            .and_drop(refuse_run_on(start))
            .and_drop(parse_whitespace)
            .map(move |value| match negative {
                true => value.copysign(Floating::infinite(true)),
                false => value,
            })
            .parse(state)
    }
}

// Refuses the infinity or the NaN opened at `start` where it goes on with a character an identifier or a numeral could continue with. The report covers all of it, and is committed, since behind a sign the two spell nothing else.
fn refuse_run_on<'a>(start: Mark) -> impl Parser<'a, ()> {
    move |state: ParserState<'a>| {
        take_while(|char: char| is_identifier_char(char) || char == '.')
            .flat_map(move |rest: &str| match rest.is_empty() {
                true => pure(()).boxed(),
                false => commit(fail_from(&start, NON_FINITE_ENDS)).boxed(),
            })
            .parse(state)
    }
}

/// A finite `Flt` literal past its sign: a decimal with a digit on each side of its dot, optionally scaled by an exponent, kept with the text it was written as. `start` is where the literal began, its sign included.
fn parse_decimal_flt<'a>(start: Mark, sign: Sign) -> impl Parser<'a, FltLit> {
    move |state: ParserState<'a>| {
        let decimal = |char: char| ".-+eE".contains(char) || char.is_ascii_digit();
        // A run with no dot before a digit is no decimal, declined where it begins so the production around it says what stands there: under a sign, `-0` and `+e5` are told what the sign leads.
        look_ahead(take_while(decimal))
            .flat_map(|run| match run.split_once('.') {
                Some((_, fraction)) if fraction.starts_with(|char: char| char.is_ascii_digit()) => {
                    pure(()).boxed()
                }
                _ => fail("expected: a floating-point literal with a dot and a decimal").boxed(),
            })
            .and_keep(take_while(decimal))
            .flat_map::<FltLit, _>(move |digits| {
                let (whole, _) = digits
                    .split_once('.')
                    .expect("a decimal's dot is read ahead");

                // Committed where the literal opens with its dot, since nothing else the grammar spells opens with a dot and a digit: uncommitted, the report would be the enclosing form's word on the dot. A name the character class admits, the `e` of `e.0`, is a projection's head and falls through.
                if whole.is_empty() {
                    return commit(fail_from(&start, NO_WHOLE_PART)).boxed();
                }

                // Narrowed by the model rather than by the host's parser, so what a literal *means* is stated in this repository like every other `Flt` value. `str::parse::<f64>` is correctly rounded and gives the same bits on every input, so the two agree; what the model adds is that the answer does not depend on the machine the compiler runs on.
                let value = match decimal_parts(digits) {
                    Some((value, scale)) => {
                        Floating::of_decimal(sign == Sign::Negative, &value, &scale)
                    }
                    // Past a decimal the exponent alone is at fault, where in `e.0` a field of `e` is read. Committed for the overflow's reason, and told as the exponent's fault: read again as a numeral and a projection, `1.0e` would leave the `e` to be told as a second term.
                    None => {
                        return match digits.split_once(['e', 'E']) {
                            Some((mantissa, exponent))
                                if decimal_parts(mantissa).is_some()
                                    && decimal_exponent(exponent).is_none() =>
                            {
                                commit(fail_from(&start, EXPONENT_IS_A_NUMBER)).boxed()
                            }
                            _ => fail("expected: a floating-point literal").boxed(),
                        };
                    }
                };

                // An overflowing magnitude rounds to the infinity of its sign, which is refused rather than taken: a decimal that overflows is almost certainly a mistake, and the infinity has literals of its own. Committed, since a dot between digits is the prefix that discriminates the literal: uncommitted, the refusal loses to the numeral, which reads the integer part and takes the `.0` after it for a projection.
                let written = match sign {
                    Sign::Negative => format!("-{digits}"),
                    Sign::Positive => format!("+{digits}"),
                    Sign::Unmarked => digits.to_string(),
                };
                match value.is_finite() {
                    true => pure(FltLit {
                        value,
                        written: Written::new(&written),
                    })
                    .boxed(),
                    false => commit(fail_from(
                        &start,
                        &[
                            "this literal overflows `Flt`",
                            "an infinity is written `+inf.0` or `-inf.0`",
                        ],
                    ))
                    .boxed(),
                }
            })
            .and_drop(parse_whitespace)
            .parse(state)
    }
}

/// Split a float literal's digits into the numeral they spell and the power of ten scaling it: `12.5e3` is `125` scaled by `2`. The grammar has already established a dot with at least one digit after it, so what is left to refuse is a malformed exponent or a stray character the character class admitted.
///
/// The same decomposition `/std/Flt/try_of_str` performs, and deliberately so — one decimal is narrowed by one routine, whether a program spells it as a literal or reads it from a string.
fn decimal_parts(digits: &str) -> Option<(Natural, Integer)> {
    let (mantissa, exponent) = match digits.split_once(['e', 'E']) {
        Some((mantissa, exponent)) => (mantissa, decimal_exponent(exponent)?),
        None => (digits, Integer::from(0)),
    };

    let (integral, fractional) = mantissa.split_once('.')?;
    let spelled = format!("{integral}{fractional}");

    if fractional.is_empty() || !spelled.bytes().all(|byte| byte.is_ascii_digit()) {
        return None;
    }

    Some((
        Natural::parse_bytes(spelled.as_bytes(), 10)?,
        exponent - Integer::from(fractional.len()),
    ))
}

/// The number an exponent spells, however many digits it takes: an optional sign and at least one decimal digit.
fn decimal_exponent(spelled: &str) -> Option<Integer> {
    let (negative, digits) = match spelled.strip_prefix('-') {
        Some(digits) => (true, digits),
        None => (false, spelled.strip_prefix('+').unwrap_or(spelled)),
    };

    if digits.is_empty() || !digits.bytes().all(|byte| byte.is_ascii_digit()) {
        return None;
    }

    let magnitude = Integer::from(Natural::parse_bytes(digits.as_bytes(), 10)?);
    Some(match negative {
        true => -magnitude,
        false => magnitude,
    })
}

pub fn parse_string_chunk<'a>(state: ParserState<'a>) -> Parsed<'a, String> {
    take_while(|char| char != '\\' && char != '"' && char != '\n')
        .flat_map(|chunk| match chunk.is_empty() {
            true => fail("empty chunk").boxed(),
            false => pure(chunk.to_string()).boxed(),
        })
        .or(take_exact("\\").and_keep(parse_escape_tail))
        .parse(state)
}

/// What follows a backslash, in either string spelling: the five one-letter escapes and the braced Unicode scalar translated, and any other character standing beside its backslash but a newline, which ends the line of a one-line string and joins a block's — an unrecognized escape is not an error, so e.g. `\%` in source yields the two literal characters `\` and `%`. `\u` alone is one of them; only `\u{` is reserved, below.
fn parse_escape_tail<'a>(state: ParserState<'a>) -> Parsed<'a, String> {
    take_exact("n")
        .map(|_| "\n".to_string())
        .or(take_exact("t").map(|()| "\t".to_string()))
        .or(take_exact("r").map(|()| "\r".to_string()))
        .or(take_exact("\\").map(|()| "\\".to_string()))
        .or(take_exact("\"").map(|()| "\"".to_string()))
        .or(parse_unicode_escape.map(|char| char.to_string()))
        .or(not_ahead("\n")
            .and_keep(take_n(1))
            .map(|char| format!("\\{char}")))
        .parse(state)
}

/// A raw newline inside a one-line string literal, a backslash before it or none, refused by name: the block form is the spelling for text that spans lines, and accepting the newline here would give one value two spellings for the formatter to choose between.
fn refuse_line_break_in_string<'a>(state: ParserState<'a>) -> Parsed<'a, ()> {
    mark()
        .and_drop(take_exact("\n").or(take_exact("\\\n")))
        .flat_map(|start| {
            commit(fail_from(
                &start,
                &[
                    "a string literal ends before its line does",
                    "close it with `\"`",
                    "or write a block string, for text that spans lines",
                    "its text stands on the lines between two `\"\"\"`",
                ],
            ))
        })
        .parse(state)
}

/// The braced Unicode escape both literal forms share: `\u{…}` with one to six hex digits naming a scalar — a surrogate, a value past `U+10FFFF`, an empty brace or a stray character is refused. It is tried only once `\u{` is read, so the brace is what reserves the form: in a string `\u` before anything else still stands for itself, and the only source this changes the meaning of is source that spelled `\u{` literally, which none did.
///
/// `curios format` keeps the escape a program wrote. A term a report or a dump prints holds no spelling, so there a scalar prints as itself.
fn parse_unicode_escape<'a>(state: ParserState<'a>) -> Parsed<'a, char> {
    take_exact("u{")
        .and_keep(commit(
            take_while(|char: char| char.is_ascii_hexdigit())
                .flat_map(|digits| {
                    // Two faults, two sentences: a reader who wrote four digits and is told to write one to six would count them again.
                    if !(1..=6).contains(&digits.len()) {
                        return fail("\\u{...} takes one to six hex digits").boxed();
                    }
                    match u32::from_str_radix(digits, 16)
                        .ok()
                        .and_then(char::from_u32)
                    {
                        Some(char) => pure(char).boxed(),
                        None => fail(vec![
                            format!("`\\u{{{digits}}}` names no character"),
                            "U+D800 through U+DFFF are surrogates, and no characters".to_string(),
                            "the last character is U+10FFFF".to_string(),
                        ])
                        .boxed(),
                    }
                })
                .and_drop(take_exact("}")),
        ))
        .parse(state)
}

/// The text a literal's span covers, as it was written.
fn written(span: &Span) -> Written {
    Written::new(&span.source.text()[span.start..span.end])
}

/// What a run of characters between single quotes is refused with: a string, which another language may quote so, is written between double quotes.
const QUOTED_RUN: &[&str] = &[
    "a character literal holds one character",
    "a string is written between double quotes, `\"...\"`",
];

/// What a quote right behind the opening one is refused with: it closes a literal that holds nothing, whether an empty string was meant or the quote itself.
const CLOSED_BEFORE_ANY: &[&str] = &[
    "a character literal holds one character, and this one holds none",
    "a single quote is written `'\\''`",
    "an empty string is written `\"\"`",
];

/// A character between single quotes. The opener and one character discriminate the literal, so a run past them that a quote on its line closes is the literal's own fault, refused from its opener: most often a string written between single quotes. A quote right behind the opener is as much its own. With no quote left on the line, nothing was written between quotes, and the closer is what is missing, asked for where it belongs.
pub fn parse_quoted_char<'a>(state: ParserState<'a>) -> Parsed<'a, CharLit> {
    mark()
        .and_drop(take_exact("'"))
        .flat_map(|start| {
            take_exact("'")
                .and_keep(commit(fail_from::<CharLit, _>(&start, CLOSED_BEFORE_ANY)))
                .or(
                    parse_written_char.and_drop(ahead().flat_map(move |rest: &str| {
                        let closed_run = !rest.starts_with('\'')
                            && rest.lines().next().is_some_and(|line| line.contains('\''));
                        match closed_run {
                            true => commit(fail_from(&start, QUOTED_RUN)).boxed(),
                            false => take_exact("'").boxed(),
                        }
                    })),
                )
        })
        .parse(state)
}

/// A character literal's value between its quotes, with the text it was written as.
fn parse_written_char<'a>(state: ParserState<'a>) -> Parsed<'a, CharLit> {
    spanned(parse_char_value)
        .map(|(span, value)| CharLit {
            value,
            written: written(&span),
        })
        .parse(state)
}

pub fn parse_char_value<'a>(state: ParserState<'a>) -> Parsed<'a, char> {
    take_exact("\\")
        .and_keep(
            take_exact("n")
                .map(|_| '\n')
                .or(take_exact("t").map(|_| '\t'))
                .or(take_exact("r").map(|_| '\r'))
                .or(take_exact("\\").map(|_| '\\'))
                .or(take_exact("'").map(|_| '\''))
                .or(parse_unicode_escape)
                // The backslash discriminates the escape, so the fault is this one rather than the first alternative's tie at the same offset, and rather than the fallback below reading the backslash as an ordinary character.
                .or(commit(fail(&[
                    "a character escape is `\\n`, `\\t`, `\\r`, `\\\\`, `\\'` or `\\u{...}`",
                    "a lone backslash is written `'\\\\'`",
                ]))),
        )
        .or(take_n(1).map(|string: &str| {
            string
                .chars()
                .next()
                .expect("`take_n(1)` takes one character")
        }))
        .parse(state)
}

pub fn parse_string_literal<'a, D: Grammar>(state: ParserState<'a>) -> Parsed<'a, Term<D>> {
    sugar::<D, _>(parse_line_str.map(ProofLiteral::Str))
        .map(|literal| Subterm::ProofLiteral(literal).into())
        .parse(state)
}

/// A one-line string literal, as the term and the pattern it spells both hold it.
pub fn parse_line_str<'a>(state: ParserState<'a>) -> Parsed<'a, StrLit> {
    take_exact("\"")
        .and_keep(spanned(many0(parse_string_chunk)))
        .and_drop(take_exact("\"").or(refuse_line_break_in_string))
        .and_drop(parse_whitespace)
        .map(|(span, chunks)| StrLit {
            written: written(&span),
            ..StrLit::line(chunks.concat())
        })
        .parse(state)
}

/// One piece of a block string literal's body, read before the block's rules are applied: what a line holds, or what ends one.
enum BlockPiece<'a> {
    Within(LinePiece<'a>),
    Newline,
    /// A backslash before a newline, with nothing but blanks between, which are stripped as any line's last ones are: the line joins the next.
    Join,
}

/// What a line of a block string literal's body holds.
enum LinePiece<'a> {
    /// A run holding no quote, backslash, newline or carriage return, or a carriage return that ends no line.
    Text(&'a str),
    /// A `"` that does not begin the closer.
    Quote,
    /// A translated escape.
    Escape(String),
}

/// Where a line of a block string literal ends: at a newline, or at a carriage return and a newline, so its value is the same however its file ends lines.
fn parse_line_break<'a>(state: ParserState<'a>) -> Parsed<'a, ()> {
    take_exact("\n").or(take_exact("\r\n")).parse(state)
}

fn parse_block_piece<'a>(state: ParserState<'a>) -> Parsed<'a, BlockPiece<'a>> {
    take_while(|char| !matches!(char, '"' | '\\' | '\n' | '\r'))
        .flat_map(|run| match run.is_empty() {
            true => fail("empty run").boxed(),
            false => pure(BlockPiece::Within(LinePiece::Text(run))).boxed(),
        })
        .or(parse_line_break.map(|()| BlockPiece::Newline))
        .or(take_exact("\r").map(|()| BlockPiece::Within(LinePiece::Text("\r"))))
        // Tried before the general escape, where the backslash would stand for itself beside the newline or the first of the blanks.
        .or(take_exact("\\")
            .and_drop(take_while(|char| char == ' ' || char == '\t'))
            .and_drop(parse_line_break)
            .map(|()| BlockPiece::Join))
        .or(take_exact("\\").and_keep(
            parse_escape_tail.map(|escaped| BlockPiece::Within(LinePiece::Escape(escaped))),
        ))
        .or(take_exact("\"")
            .and_drop(not_ahead("\"\""))
            .map(|()| BlockPiece::Within(LinePiece::Quote)))
        .parse(state)
}

/// A block string literal: `"""` and a newline, the lines, then a newline, optional whitespace and `"""`. Both delimiters take their newline, so the value is exactly the lines between, joined by newlines.
///
/// The rules the body is read under, in order: the leading whitespace the non-blank lines and the closer's line share is removed from each line, so a block reads at the indentation of the code around it and content indented past the closer keeps the difference; a whitespace-only line becomes an empty line and takes no part in that prefix; trailing whitespace is stripped from every line; then the escapes stand, translated after the stripping so `\u{20}` spells a space the stripping would take, and a backslash before a newline joins the two lines. The escapes are the one-line form's — a `"` inside is itself and three quotes are spelled `\"""` — so the two spellings differ in nothing but the newlines and the indentation.
///
/// Refusals are the delimiters': an opener followed by anything but a newline, and a closer that is not alone on its line, each named from where it stands.
pub fn parse_block_string_literal<'a, D: Grammar>(state: ParserState<'a>) -> Parsed<'a, Term<D>> {
    sugar::<D, _>(parse_block_str.map(ProofLiteral::Str))
        .map(|literal| Subterm::ProofLiteral(literal).into())
        .parse(state)
}

/// A block string literal, as the term and the pattern it spells both hold it: see [`parse_block_string_literal`].
pub fn parse_block_str<'a>(state: ParserState<'a>) -> Parsed<'a, StrLit> {
    mark()
        .flat_map(|open| {
            take_exact("\"\"\"")
                .and_drop(take_while(|char| char == ' ' || char == '\t'))
                // The refusal consumes the offending character before failing, so it stands past the choice point and wins the tie a same-offset failure would lose.
                .and_drop(parse_line_break.or(take_n(1).flat_map(move |_| {
                    commit(fail_from(
                        &open,
                        &[
                            "a block string literal opens with `\"\"\"` and a newline",
                            "its text begins on the next line",
                        ],
                    ))
                })))
                // Past the opener and its newline this is a block literal and nothing else, so an unterminated one says so.
                .and_keep(commit(
                    spanned(many0(parse_block_piece)).and(mark).and_drop(
                        take_exact("\"\"\"").map_err(
                            "a block string literal closes with `\"\"\"` on a line of its own",
                        ),
                    ),
                ))
                .flat_map(|((span, pieces), close)| match assemble_block(pieces) {
                    Ok((value, shared)) => pure(StrLit {
                        written: Written::new(&written_block(
                            &span.source.text()[span.start..span.end],
                            shared,
                        )),
                        ..StrLit::block(value)
                    })
                    .boxed(),
                    Err(message) => commit(fail_from(&close, message)).boxed(),
                })
        })
        .and_drop(parse_whitespace)
        .parse(state)
}

/// How far the string or character literal `text` opens with runs, whatever its value: as far as its reader takes one whose value it accepts. One that nothing closes hides as little as it can: a one-line string the rest of its line; a block string its opener's line; and a character its opener alone. `None` where `text` opens with none.
pub fn literal_extent(text: &str) -> Option<usize> {
    if let Some(body) = text.strip_prefix("\"\"\"") {
        let closer = unescaped(body, |rest| rest.starts_with("\"\"\""));
        return Some(closer.map_or_else(|| line_end(text), |at| 3 + at + 3));
    }
    if let Some(body) = text.strip_prefix('"') {
        return Some(
            match unescaped(body, |rest| rest.starts_with('"') || ends_its_line(rest)) {
                Some(at) if body[at..].starts_with('"') => 1 + at + 1,
                Some(at) => 1 + at,
                None => text.len(),
            },
        );
    }

    let body = text.strip_prefix('\'')?;
    let end = unescaped(body, |rest| rest.starts_with('\'') || ends_its_line(rest));
    Some(match end {
        Some(at) if body[at..].starts_with('\'') => 1 + at + 1,
        Some(_) | None => 1,
    })
}

/// Whether the line a one-line string or a character stands on ends at `rest`: no backslash carries either past it.
fn ends_its_line(rest: &str) -> bool {
    rest.starts_with('\n') || rest.starts_with("\\\n")
}

/// The first place in a literal's `body` where `ends` holds of the text left, no backslash standing before it.
fn unescaped(body: &str, ends: impl Fn(&str) -> bool) -> Option<usize> {
    let mut chars = body.char_indices();
    while let Some((at, char)) = chars.next() {
        if ends(&body[at..]) {
            return Some(at);
        }
        if char == '\\' {
            chars.next();
        }
    }

    None
}

/// A block's lines as they were written, from its body's text up to its closer: each past the `shared` indentation the reader removed, a blank one empty and each without the trailing blanks the reader strips, so written back at any indentation they read as the same value.
fn written_block(body: &str, shared: usize) -> String {
    let mut lines = body.split('\n').collect::<Vec<_>>();
    lines.pop();
    lines
        .into_iter()
        .map(|line| {
            // Each of these was ended by the newline it was split at, so a carriage return before that is a part of the line's end.
            let line = line.strip_suffix('\r').unwrap_or(line);
            match line.trim_start_matches([' ', '\t']).is_empty() {
                true => "",
                false => line[shared..].trim_end_matches([' ', '\t']),
            }
        })
        .collect::<Vec<_>>()
        .join("\n")
}

/// The value a block's pieces spell, under the rules `parse_block_string_literal` states, with the length of the indentation its lines share with its closer, or the refusal for a closer that shares its line with content.
fn assemble_block(pieces: Vec<BlockPiece<'_>>) -> Result<(String, usize), &'static [&'static str]> {
    // The physical lines, each with whether a backslash joined it to the next; the last is the closer's.
    let mut lines: Vec<(Vec<LinePiece<'_>>, bool)> = vec![(Vec::new(), false)];
    for piece in pieces {
        match piece {
            BlockPiece::Newline => lines.push((Vec::new(), false)),
            BlockPiece::Join => {
                lines.last_mut().expect("one line at least").1 = true;
                lines.push((Vec::new(), false));
            }
            BlockPiece::Within(piece) => lines.last_mut().expect("one line at least").0.push(piece),
        }
    }

    let (closer, _) = lines.pop().expect("one line at least");
    let closer_indent = match closer.as_slice() {
        [] => "",
        [LinePiece::Text(text)] if is_whitespace(text) => text,
        _ => {
            return Err(&[
                "a block string closes with a newline, its indentation and `\"\"\"`",
                "three quotes inside it are written `\\\"\"\"`",
            ]);
        }
    };

    // The backslash that joins a line to the next stands on it, so a line holding nothing else is written and not blank.
    let is_blank = |(line, joined): &(Vec<LinePiece<'_>>, bool)| match line.as_slice() {
        _ if *joined => false,
        [] => true,
        [LinePiece::Text(text)] => is_whitespace(text),
        _ => false,
    };

    let shared = lines
        .iter()
        .filter(|line| !is_blank(line))
        .map(|(line, _)| indent_of(line))
        .chain([closer_indent])
        .reduce(common_prefix)
        .unwrap_or("");

    let mut value = String::new();
    for (index, written) in lines.iter().enumerate() {
        let (line, joined) = written;
        if !is_blank(written) {
            for (position, piece) in line.iter().enumerate() {
                match piece {
                    LinePiece::Text(text) => {
                        let mut text: &str = text;
                        if position == 0 {
                            text = &text[shared.len()..];
                        }
                        if position + 1 == line.len() && !joined {
                            text = text.trim_end_matches([' ', '\t']);
                        }
                        value.push_str(text);
                    }
                    LinePiece::Quote => value.push('"'),
                    LinePiece::Escape(escaped) => value.push_str(escaped),
                }
            }
        }
        if index + 1 < lines.len() && !joined {
            value.push('\n');
        }
    }

    Ok((value, shared.len()))
}

/// The whitespace a line opens with: the part of a leading run that the shared prefix is taken from.
fn indent_of<'s>(line: &[LinePiece<'s>]) -> &'s str {
    match line.first() {
        Some(LinePiece::Text(text)) => {
            &text[..text.len() - text.trim_start_matches([' ', '\t']).len()]
        }
        _ => "",
    }
}

fn is_whitespace(text: &str) -> bool {
    text.trim_matches([' ', '\t']).is_empty()
}

/// The longest prefix `a` and `b` share, as a slice of `a`.
fn common_prefix<'s>(a: &'s str, b: &str) -> &'s str {
    let shared = a
        .char_indices()
        .zip(b.chars())
        .take_while(|((_, x), y)| x == y)
        .map(|((offset, x), _)| offset + x.len_utf8())
        .last()
        .unwrap_or(0);
    &a[..shared]
}

// One entry of a `Bytes` literal, mirroring `parse_list_entry`: a `..` spread contributing a whole packed value, or a plain term contributing a single atom. A constant atom has no spelling of its own — `0x48` is an ordinary numeral term realized at `Byte` by elaboration, and lowering folds adjacent constants into a packed run rather than a chain of appends (see `into_core`'s `lower_bytes_literal`).
fn parse_bytes_entry<'a, D: Grammar>(state: ParserState<'a>) -> Parsed<'a, BytesSegment<D>> {
    sugar::<D, _>(parse_literal("..").and_keep(parse_term::<D>))
        .map(BytesSegment::Spread)
        .or(parse_term::<D>.map(BytesSegment::Atom))
        .parse(state)
}

// A `Bytes` literal `0x[0x48, b, ..rest]` (empty `0x[]`) — the packed sibling of the `List` literal, told apart by the prefix glued to the bracket, which no name can be and no numeral is, since a hexadecimal numeral takes a digit after its `0x`. Only that junction is tight: past the `[` the literal lexes like any other bracketed list, so whitespace, a trailing comma, and arbitrary (unparenthesized) element and spread terms are all free. A bracket glued to a name is no literal, so `x[1]` is not one.
pub fn parse_bytes_literal<'a, D: Grammar>(state: ParserState<'a>) -> Parsed<'a, Term<D>> {
    parse_literal("0x[")
        .and_keep(sep_by0_trailing(parse_bytes_entry, || parse_literal(",")))
        .and_drop(parse_literal("]"))
        .map(|segments| Subterm::Literal(Literal::Bytes(segments)))
        .map(Into::into)
        .parse(state)
}

// One entry of a `List` literal: a `..` spread contributing a whole list, or a plain element. As in a `Bytes` literal, brackets and commas delimit, so spreads take full terms and `[.. xs]` may be spaced.
pub fn parse_list_entry<'a, D: Grammar>(state: ParserState<'a>) -> Parsed<'a, ListEntry<D>> {
    parse_literal("..")
        .and_keep(parse_term::<D>)
        .map(ListEntry::Spread)
        .or(parse_term::<D>.map(ListEntry::Elem))
        .parse(state)
}

// A `List` literal `[e0, ..rest, e1, …]` (empty `[]`) — the native contiguous-sequence sibling of the packed binary literals. Builds a `Literal::List` directly (the element type is an implicit the literal cannot name; core elaboration infers it); spreads splice in place, any position and count.
pub fn parse_list_literal<'a, D: Grammar>(state: ParserState<'a>) -> Parsed<'a, Term<D>> {
    sugar::<D, _>(
        parse_literal("[")
            .and_keep(sep_by0_trailing(parse_list_entry, || parse_literal(",")))
            .and_drop(parse_literal("]")),
    )
    .map(|entries| Subterm::Literal(Literal::List(entries)).into())
    .parse(state)
}

pub fn parse_bool_intrinsic<'a, D: Grammar>(state: ParserState<'a>) -> Parsed<'a, Term<D>> {
    parse_keyword(Keyword::False)
        .map(|()| Subterm::Literal(Literal::Bool(false)))
        .or(parse_keyword(Keyword::True).map(|()| Subterm::Literal(Literal::Bool(true))))
        .map(Into::into)
        .parse(state)
}

// Intrinsic types and operations are not surface syntax — they live in `/sys` (see `curios-prelude-build`'s `sys_module.rs`) and parse as ordinary names. Only genuine literals (and the boolean keywords) are here.
