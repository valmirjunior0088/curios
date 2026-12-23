#[cfg(test)]
mod test_support;

#[cfg(test)]
mod body_layout_tests;
#[cfg(test)]
mod call_layout_tests;
#[cfg(test)]
mod ladder_layout_tests;
#[cfg(test)]
mod list_layout_tests;

use {
    super::{
        Alternative, Apply, Argument, Binder, Blank, BytesSegment, CasePayloadParam, CharLit,
        ConceptField, CoreEntry, CoreForm, CoreHead, CoreIntrinsic, CoreItem, CoreNominals,
        CoreText, CoreValue, Decorated, DecoratorField, Dialect, Doc, Elements, Field, FltLit,
        Func, FuncParam, FuncSignature, FuncSugarParam, FuncType, FuncTypeParam, GroupItem, Guard,
        HeadlessArm, HeadlessMatch, InductIndex, Infix, Intrinsic, IntrinsicForm, Label,
        LambdaSignature, Let, LetSignature, ListEntry, Literal, Match, MatchPattern,
        MatchPatternField, Name, NatLiteral, Nested, NumLit, Operand, Pattern, PatternField,
        Program, Proj, ProofLiteral, Radix, Shown, ShownForm, Slot, StrLit, StructField, StructLit,
        StructLitEntry, StructMatchPattern, StructPattern, Subterm, Term, TopCase, TopConcept,
        TopForeign, TopInduct, TopItem, TopLet, TopMod, TopStruct, TopTest, TopUse, TopWitness,
        Tuple, TupleField, TuplePattern, TupleType, TupleTypeParam, UseGroup, VariantPattern,
        WitnessField, intrinsic_form, intrinsic_path,
    },
    crate::{
        ELIDED, Entrypoint, FlatMatch, Module, Writer, level_parts_text, op_precedence,
        written_intrinsic,
    },
    curios_abi::{NEVER, ResultShape, WireResults, WireReturn, WireSignature, WireType},
    curios_common::{Keyword, Plicity, SyntaxRegistry, recurse},
    curios_num::Natural,
    curios_parse::unseen,
    curios_print::{
        FillItem, Printer, ends, fill, flat, flow, group, group_within, hang, hard_line, if_break,
        indent, line, named, named_at, own_line_if_broken, part, pure, reached, run_printer,
        sep_flat, soft_line, word,
    },
    std::{fmt, iter},
};

/// `written` as the printer writes it, set apart as one of the language's words ([`word`]): what a renderer that paints the words reads, rather than the text again, so a name spelled as a word stays a name.
fn keyword(written: Keyword) -> Printer {
    word(written.spelling())
}

/// The words a head opens with, each followed by its space: `let `, `and induct `.
fn lead(words: &[Keyword]) -> Printer {
    flat(
        words
            .iter()
            .map(|written| flat([keyword(*written), pure(" ")]))
            .collect::<Vec<_>>(),
    )
}

fn print_plicity(plicity: Plicity) -> Printer {
    match plicity {
        Plicity::Implicit => pure("@"),
        Plicity::Witness => lead(&[Keyword::Use]),
        Plicity::Explicit => pure(""),
    }
}

/// A bracketed **sequence**: flat when the group fits (`f(a, b)`), otherwise one element per line at the next indent with the closer *riding* the last one (`c)`).
///
/// The closer rides because the last element already ends the sequence; following it with `,` and a bracket on a line of its own spends two lines on punctuation. Calls, tuple literals and types, and variant payloads are all this shape — what they delimit is a run of expressions, and none of them cares what kind the last one is. [`listed_block`] is this shape padded, for the brace forms that read as records.
fn listed(open: impl Into<String>, items: Vec<Printer>, close: &'static str) -> Printer {
    let open = pure(open);
    if items.is_empty() {
        return flat([open, indent(ends()), pure(close)]);
    }
    group(flat([
        open,
        indent(flat([
            soft_line(),
            sep_flat(items, || flat([pure(","), line()])),
            ends(),
        ])),
        pure(close),
    ]))
}

/// A bracketed **record**: [`listed`] with its braces padded — `{ a, b }` flat, and broken one field per line with the closer riding the last after a space (`c }`). Struct literals and patterns take this shape.
///
/// The padding is what sets a record's braces apart from a tuple type's, which [`listed`] prints bare (`{a: Nat}`), and the riding closer keeps it for the same reason.
fn listed_block(open: impl Into<String>, items: Vec<Printer>, close: &'static str) -> Printer {
    let open = pure(open);
    if items.is_empty() {
        return flat([open, indent(ends()), pure(close)]);
    }
    group(flat([
        open,
        indent(flat([
            line(),
            sep_flat(items, || flat([pure(","), line()])),
            ends(),
        ])),
        pure(" "),
        pure(close),
    ]))
}

/// A parenthesized **binder telescope** — a `let`, `satisfy`, `struct`, `concept` or `induct` parameter list: flat with no padding (`(a: Nat, b: Nat)`), and broken with a trailing comma and the closer on a line of its own.
///
/// A closer that does not ride, where [`listed`]'s does, for two reasons. A telescope is a thing that *grows*: with the closer riding, adding a parameter is a two-line change, because the line above has to give the bracket up and take a comma. And where the declaration that follows opens a brace body — every one of these but `let` — a riding closer leaves the last parameter and the first field at one indent, with only the `)` buried mid-line to say which is which.
///
/// No enclosing `group`, because the extent of the group is the caller's: a `let` measures the telescope together with its `-> output`, and a `satisfy` with the application it concludes, so the parameters break first and what follows them gets a fresh line, while the others measure the parentheses alone.
fn telescope(items: Vec<Printer>) -> Printer {
    flat([
        pure("("),
        indent(flat([
            soft_line(),
            sep_flat(items, || flat([pure(","), line()])),
            if_break("", ","),
            ends(),
        ])),
        soft_line(),
        pure(")"),
    ])
}

/// The wrapping counterpart to [`listed`], for a bracketed run of short interchangeable atoms: the items begin on the opening delimiter's own line and wrap across as many lines as they need, each continuation at the next indent.
///
/// [`listed`] is the right shape for a structure — when one part needs its own line they all take one. A run of names is not a structure, and giving an import that treatment spends a line per name.
///
/// No enclosing `group`, and that absence *is* the layout. A group asks whether the whole run fits on one line, which is the wrong question to put to content that would rather wrap: answering no would break a `soft_line` after the delimiter and spend a line on nothing but the delimiter itself. A fill needs no such permission, deciding each gap for itself, so the first name rides the delimiter and only the wraps are indented. Items arrive as plain strings and their commas are attached here, so the fill inserts only the gap between them.
fn filled(open: &'static str, items: Vec<Printer>, close: &'static str) -> Printer {
    if items.is_empty() {
        return pure(format!("{open}{close}"));
    }
    let last = items.len() - 1;
    let entries = items
        .into_iter()
        .enumerate()
        .map(|(index, item)| match index == last {
            true => item,
            false => flat([item, pure(",")]),
        })
        .collect::<Vec<_>>();
    flat([
        pure(open),
        indent(flat([fill(entries), ends()])),
        pure(close),
    ])
}

/// Whether a term prints as one indivisible piece — a name, a numeral, a character, a one-line string, a projection off one, or a form its dialect says is one — so that a run of them has no break of its own.
fn is_atom<D: Layout>(term: &Term<D>) -> bool {
    match term.as_subterm() {
        Subterm::Name(_) | Subterm::NumLit(_) | Subterm::Literal(Literal::Flt(_)) => true,
        Subterm::ProofLiteral(literal) => match D::sugared(literal) {
            ProofLiteral::Char(_) => true,
            ProofLiteral::Str(literal) => !literal.block,
        },
        Subterm::Proj(Proj { head, .. }) => is_atom(head),
        Subterm::Form(form) => D::form_is_atom(form),
        _ => false,
    }
}

/// Whether a term carries a break of its own that a call can hand its layout to — a list, a packed literal or a tuple of two or more fields, which break inside the brackets, a lambda, whose body rides its arrow and breaks below it, or a block string, whose opener rides the line and whose lines hang below it: see [`TreePrinter::riding_call`].
fn carries_its_own_break<D: Layout>(term: &Term<D>) -> bool {
    match term.as_subterm() {
        Subterm::Literal(Literal::List(entries)) => !D::sugared(entries).is_empty(),
        Subterm::Literal(Literal::Bytes(segments)) => !segments.is_empty(),
        Subterm::Tuple(Tuple { fields }) => fields.len() >= 2,
        Subterm::Func(_) => true,
        Subterm::ProofLiteral(literal) => {
            matches!(D::sugared(literal), ProofLiteral::Str(literal) if literal.block)
        }
        _ => false,
    }
}

/// Whether an argument list hands its break to its last argument: one that carries a break of its own, after nothing but atoms.
fn hugs<D: Layout>(arguments: &[Argument<D>]) -> bool {
    arguments.split_last().is_some_and(|(last, leading)| {
        carries_its_own_break(&last.term) && leading.iter().all(|argument| is_atom(&argument.term))
    })
}

/// What a chain of applications is applied to: the head under every argument list.
fn chain_base<D: Layout>(term: &Term<D>) -> &Term<D> {
    match term.as_subterm() {
        Subterm::Apply(Apply { head, .. }) => chain_base(head),
        _ => term,
    }
}

/// An argument list with no break of its own: its arguments joined by `, `, any break left to what they carry.
fn unbroken(items: Vec<Printer>) -> Printer {
    flat([
        pure("("),
        sep_flat(items, || pure(", ")),
        indent(ends()),
        pure(")"),
    ])
}

/// An argument list's parentheses with a break after the opener and between its arguments, one level in, and the closer riding the last: flat or broken as the group around it is.
fn argument_lines(items: Vec<Printer>) -> Printer {
    flat([
        pure("("),
        indent(flat([
            soft_line(),
            sep_flat(items, || flat([pure(","), line()])),
            ends(),
        ])),
        pure(")"),
    ])
}

/// A string literal in the spelling it was written in: a block, or one line with its escapes — its text as written where it was read from one, see [`visible`].
fn print_string_literal(literal: &StrLit) -> Printer {
    match (literal.block, literal.written.text()) {
        (true, written) => print_block_string(&literal.value, written),
        (false, Some(written)) => pure(format!("\"{}\"", visible(written))),
        (false, None) => pure(format!(
            "\"{}\"",
            literal
                .value
                .chars()
                .map(|character| match character {
                    '"' => "\\\"".to_string(),
                    '\\' => "\\\\".to_string(),
                    '\n' => "\\n".to_string(),
                    '\t' => "\\t".to_string(),
                    '\r' => "\\r".to_string(),
                    hidden if unseen(hidden) => braced_escape(hidden),
                    _ => character.to_string(),
                })
                .collect::<String>()
        )),
    }
}

/// A block string literal, printed as its lines and then its closer, each on a line of its own, at the opener's column where the opener begins its line and one level in from that line where the opener rides it (see [`hang`]), so the indentation the closer and the lines share is where the code around them puts it and a line indented past the closer keeps the difference: the lines as they were written where it was read from them, see [`visible`], and otherwise the lines of its value, each spelled to read back as itself. A line prints at the closer's column, so the leading whitespace past it is what a reader keeps, and nothing is removed here — while a value's trailing whitespace, tabs, carriage returns, backslashes and every third consecutive quote are escaped, since the reader would strip, mistake or close on them. A scalar prints as itself, as in the one-line form, but for any other control character, which prints as its braced escape.
fn print_block_string(value: &str, written: Option<&str>) -> Printer {
    let mut body = Vec::new();
    let lines = match written {
        Some(written) => written.split('\n').map(visible).collect::<Vec<_>>(),
        None => value.split('\n').map(spell_block_line).collect(),
    };
    for line in lines {
        body.push(hard_line());
        body.push(pure(line));
    }
    body.push(hard_line());
    body.push(pure("\"\"\""));
    hang(flat([pure("\"\"\""), flat(body)]))
}

/// One line of a block string literal's value, spelled so that it reads back as itself.
fn spell_block_line(line: &str) -> String {
    let kept = line.trim_end_matches(' ').len();
    let mut spelled = String::with_capacity(line.len());
    let mut quotes = 0;
    for (offset, character) in line.char_indices() {
        match character {
            '"' if quotes == 2 => {
                spelled.push_str("\\\"");
                quotes = 0;
                continue;
            }
            '"' => quotes += 1,
            '\\' => spelled.push_str("\\\\"),
            '\t' => spelled.push_str("\\t"),
            '\r' => spelled.push_str("\\r"),
            ' ' if offset >= kept => spelled.push_str("\\u{20}"),
            hidden if unseen(hidden) => spelled.push_str(&braced_escape(hidden)),
            _ => spelled.push(character),
        }
        if character == '"' {
            spelled.push('"');
        } else {
            quotes = 0;
        }
    }
    spelled
}

/// The always-broken brace block a `struct`, `concept`, or `satisfy` body is: one field per line at the next indent with a trailing comma, the closing brace at the opening's column, regardless of how little would fit flat. An empty body prints the bare delimiters.
fn listed_hard(open: &'static str, items: Vec<Printer>, close: &'static str) -> Printer {
    if items.is_empty() {
        return flat([pure(open), indent(ends()), pure(close)]);
    }
    flat([
        pure(open),
        indent(flat([
            hard_line(),
            sep_flat(items, || flat([pure(","), hard_line()])),
            pure(","),
            ends(),
        ])),
        hard_line(),
        pure(close),
    ])
}

/// Whether a term is itself an arm ladder — the arm body that forces its enclosing ladder to break.
///
/// Nested flat, two ladders put both their `end`s on one line and nothing says which closes which: `match b | true => match c | true => false | false => true end | false => c end`. Breaking the outer gives every `end` a column that names what it closes. This is about pairing delimiters by eye, not about density — which is why it applies at any width.
fn is_ladder<D: Layout>(body: &Term<D>) -> bool {
    matches!(
        body.as_subterm(),
        Subterm::Match(_) | Subterm::HeadlessMatch(_)
    )
}

/// A `Flt` literal as written, and one the compiler built in its canonical spelling: a finite value as its signed decimal, and the values no decimal spells as their literals, `+inf.0`, `-inf.0`, `+nan.0` and `-nan.0`. Source spells no other NaN, so the syntax holds none.
fn print_flt(literal: FltLit) -> Printer {
    if let Some(written) = literal.written.text() {
        return pure(written);
    }
    let value = literal.value;
    if !value.is_finite() {
        let sign = match value.abs().to_bits() == value.to_bits() {
            true => "+",
            false => "-",
        };
        let word = match value.is_nan() {
            true => "nan",
            false => "inf",
        };
        return pure(format!("{sign}{word}.0"));
    }

    // `Display` for `f64` never uses exponent notation (that is `{:e}`), so decimalizing is one suffix check.
    let mut string = f64::from(value).to_string();

    if !string.contains('.') {
        string.push_str(".0");
    }

    if !string.starts_with('-') {
        string.insert(0, '+');
    }

    pure(string)
}

impl<D: Layout> TreePrinter<D> {
    /// A binder: its word, under what Curios/Core's decorator states of the label Core keeps for it.
    fn binder(self, binder: Binder<D>) -> Printer {
        D::bound(self, binder.core, pure(binder.label))
    }

    /// `_`, under what Curios/Core's decorator states of the label Core keeps for the binder its position takes.
    fn blank(self, blank: Blank<D>) -> Printer {
        D::bound(self, blank.core, pure("_"))
    }

    /// A binder or `_`, where a pattern binds the part it reaches.
    fn slot(self, slot: Slot<D>) -> Printer {
        match slot {
            Slot::Binder(binder) => self.binder(binder),
            Slot::Wildcard(blank) => self.blank(blank),
        }
    }

    fn pattern_field(self, field: PatternField<D>) -> Printer {
        match field.label {
            Some(label) => flat([
                pure(label),
                pure(" = "),
                self.pattern(field.value.into_inner()),
            ]),
            None => self.pattern(field.value.into_inner()),
        }
    }

    /// A binder pattern: a plain name, a tuple pattern, a struct pattern, or a constructor — the literal mirror of the `Tuple`/`StructLit` term-printing arms below, with `Term` replaced by `Pattern`, and of a match's constructor pattern.
    fn pattern(self, pattern: Pattern<D>) -> Printer {
        recurse(|| match pattern {
            Pattern::Binder(binder) => self.binder(binder),
            Pattern::Wildcard(blank) => self.blank(blank),
            Pattern::Tuple(tuple) => {
                let TuplePattern { fields, .. } = D::into_sugared(tuple);
                if fields.len() == 1 {
                    let field = fields
                        .into_iter()
                        .next()
                        .expect("a tuple of one field holds it");
                    // A tuple pattern of one field takes its comma, labeled or not: `(x)` is a grouped pattern.
                    flat([pure("("), self.pattern_field(field), pure(",)")])
                } else {
                    listed(
                        "(",
                        fields
                            .into_iter()
                            .map(|field| self.pattern_field(field))
                            .collect(),
                        ")",
                    )
                }
            }
            Pattern::Struct(structure) => {
                let StructPattern { head, fields } = D::into_sugared(structure);
                flat([
                    pure(head.join()),
                    pure(" "),
                    listed_block(
                        "{",
                        fields
                            .into_iter()
                            .map(|(plicity, field)| {
                                flat([print_plicity(plicity), self.pattern_field(field)])
                            })
                            .collect(),
                        "}",
                    ),
                ])
            }
            Pattern::Variant(variant) => {
                let VariantPattern { tag, args } = D::into_sugared(variant);
                flat([
                    pure(tag),
                    listed(
                        "(",
                        args.into_iter()
                            .map(|(plicity, pattern)| {
                                flat([print_plicity(plicity), self.pattern(pattern.into_inner())])
                            })
                            .collect(),
                        ")",
                    ),
                ])
            }
        })
    }

    fn match_pattern_field(self, field: MatchPatternField<D>) -> Printer {
        match field.label {
            Some(label) => flat([
                pure(label),
                pure(" = "),
                self.match_pattern(field.value.into_inner()),
            ]),
            None => self.match_pattern(field.value.into_inner()),
        }
    }

    /// An arm's alternatives: on one line where they fit, and otherwise from the arm's line with each continuation at the arm's column, after its bar. Short atoms pack as many to a line as fit, as a list's simple entries do, and an alternative that takes something apart stands on a line of its own. Each marks where its pattern ends, for the reason a term is marked — see `term_followed`: a literal leaf may be spelled another way than it was written.
    fn alternatives(
        self,
        first: Alternative<D>,
        others: impl IntoIterator<Item = Alternative<D>>,
    ) -> Printer {
        let items = iter::once(first)
            .chain(others)
            .enumerate()
            .map(|(index, alternative)| {
                let written = match alternative.span {
                    Some(span) => reached(span.end),
                    None => flat([]),
                };
                let bar = match index {
                    0 => flat([]),
                    _ => pure("| "),
                };

                FillItem {
                    compact: packs(&alternative.pattern),
                    printer: flat([bar, self.match_pattern(alternative.pattern), written]),
                }
            })
            .collect::<Vec<_>>();

        group(flow(items))
    }

    /// An arm's guards after what the arm writes before them: on the arm's line where its head fits there, and otherwise each on a line of its own at the arm's column, led by its comma, as an alternative after the first is led by its bar.
    fn guards(self, guards: impl IntoIterator<Item = Guard<D>>) -> Printer {
        flat(
            guards
                .into_iter()
                .map(|guard| {
                    flat([
                        if_break(",", ""),
                        line(),
                        if_break("", ", "),
                        self.guard(guard),
                    ])
                })
                .collect::<Vec<_>>(),
        )
    }

    /// A guard: a condition, or `let`, a pattern and the value it matches, each term an operand, as the grammar reads it.
    fn guard(self, guard: Guard<D>) -> Printer {
        match guard {
            Guard::Holds(condition) => self.operand(condition, 0),
            Guard::Binds { pattern, value } => flat([
                keyword(Keyword::Let),
                pure(" "),
                self.alternatives(*pattern, []),
                pure(" = "),
                self.operand(value, 0),
            ]),
        }
    }

    /// A match-arm pattern: a plain binder, an inductive constructor tag applied to sub-patterns, a tuple pattern, or a struct pattern — the refutable counterpart of [`TreePrinter::pattern`] (see `MatchPattern`'s doc comment). `Variant` stays positional (constructors have no field labels); `Tuple`/`Struct` mirror [`TreePrinter::pattern`]'s own field-printing exactly.
    fn match_pattern(self, pattern: MatchPattern<D>) -> Printer {
        recurse(|| match pattern {
            MatchPattern::Binder(binder) => self.binder(binder),
            MatchPattern::Wildcard(blank) => self.blank(blank),
            MatchPattern::Variant { tag, args } => flat([
                pure(tag),
                listed(
                    "(",
                    args.into_iter()
                        .map(|(plicity, pattern)| {
                            flat([print_plicity(plicity), self.nested(pattern)])
                        })
                        .collect(),
                    ")",
                ),
            ]),
            MatchPattern::Tuple(fields) => {
                let fields = D::into_sugared(fields);
                if fields.len() == 1 {
                    let field = fields
                        .into_iter()
                        .next()
                        .expect("a tuple of one field holds it");
                    // A tuple pattern of one field takes its comma, labeled or not: `(x)` is a grouped pattern.
                    flat([pure("("), self.match_pattern_field(field), pure(",)")])
                } else {
                    listed(
                        "(",
                        fields
                            .into_iter()
                            .map(|field| self.match_pattern_field(field))
                            .collect(),
                        ")",
                    )
                }
            }
            MatchPattern::Struct(structure) => {
                let StructMatchPattern { head, fields } = D::into_sugared(structure);
                flat([
                    pure(head.join()),
                    pure(" "),
                    listed_block(
                        "{",
                        fields
                            .into_iter()
                            .map(|(plicity, field)| {
                                flat([print_plicity(plicity), self.match_pattern_field(field)])
                            })
                            .collect(),
                        "}",
                    ),
                ])
            }
            MatchPattern::Bool(false) => keyword(Keyword::False),
            MatchPattern::Bool(true) => keyword(Keyword::True),
            MatchPattern::Char(character) => print_char_literal(D::into_sugared(character)),
            MatchPattern::Str(literal) => print_string_literal(D::sugared(&literal)),
            MatchPattern::Numeral(numeral) => pure(spelled_numeral(&numeral)),
            MatchPattern::Form(form) => D::pattern_form(self, form),
            MatchPattern::Successor {
                predecessor,
                step: NatLiteral(step, radix),
            } => flat([
                self.slot(predecessor),
                pure(" + "),
                pure(format_radix(&step, radix)),
            ]),
            MatchPattern::List(elements) => self.run("[", elements),
            MatchPattern::Bytes(elements) => self.run("0x[", elements),
        })
    }

    /// A run under its bracket `open`, laid out as the literal that builds the value is: its elements, then its rest where it is open.
    fn run(self, open: &'static str, elements: Elements<D>) -> Printer {
        let entries = match elements {
            Elements::Closed(elements) => elements
                .into_iter()
                .map(|element| self.nested(element))
                .collect(),
            Elements::Open { first, then, rest } => iter::once(first)
                .chain(then)
                .map(|element| self.nested(element))
                .chain(iter::once(flat([pure(".."), self.slot(rest)])))
                .collect(),
        };

        listed(open, entries, "]")
    }

    /// What stands where a pattern nests in another: a slot, or the pattern a program nests there.
    fn nested(self, nested: Nested<D>) -> Printer {
        match nested {
            Nested::Slot(slot) => self.slot(slot),
            Nested::Pattern(pattern) => self.match_pattern(D::into_sugared(pattern).into_inner()),
        }
    }
}

/// Whether an alternative is a short atom a run of them packs: a binder, a literal, or a constructor over no payload.
fn packs<D: Dialect>(pattern: &MatchPattern<D>) -> bool {
    match pattern {
        MatchPattern::Binder(_)
        | MatchPattern::Wildcard(_)
        | MatchPattern::Bool(_)
        | MatchPattern::Char(_)
        | MatchPattern::Numeral(_)
        | MatchPattern::Form(_) => true,
        MatchPattern::Str(literal) => !D::sugared(literal).block,
        MatchPattern::Variant { args, .. } => args.is_empty(),
        MatchPattern::List(elements) | MatchPattern::Bytes(elements) => {
            matches!(elements, Elements::Closed(elements) if elements.is_empty())
        }
        MatchPattern::Tuple(_) | MatchPattern::Struct { .. } | MatchPattern::Successor { .. } => {
            false
        }
    }
}

/// A numeral as it is written: its sign, then its magnitude in the radix it was written in, the one spelling a term's numeral and a pattern's share.
fn spelled_numeral(NumLit { value, radix }: &NumLit) -> String {
    format!(
        "{}{}",
        value.sign().symbol(),
        format_radix(&value.magnitude(), *radix)
    )
}

// Zero-padded to the width the literal was written at. A `digits` of `0` — a numeral the compiler minted — asks for no minimum, which is the natural width.
fn format_radix(n: &Natural, radix: Radix) -> String {
    match radix {
        Radix::Dec(digits) => format!("{n:0digits$}"),
        Radix::Hex(digits) => format!("0x{n:0digits$X}"),
        Radix::Bin(digits) => format!("0b{n:0digits$b}"),
    }
}

/// `/sys`'s own trees as they stand: each operand as it is, and each declaration of `/sys` a form names by the path a reader writes it by ([`intrinsic_path`]) under the root `sys` — `/sys/Bool`, a carrier by the name `/sys` hoists it to. Absolute, because `/sys` imports nothing, so it is the name a page resolves to link it and spells below `/sys` to show it.
struct Quoted {
    sys: &'static str,
}

impl<D: Dialect> Writer<Term<D>, D> for Quoted {
    fn operand(&self, operand: Term<D>) -> Option<Term<D>> {
        Some(operand)
    }

    fn sys(&self, path: &str) -> Option<Term<D>> {
        Some(Subterm::Name(Name::new(true, intrinsic_path(self.sys, path))).into())
    }
}

/// The documentation comment above what `doc` documents: every line printed as written, each on a line of its own.
fn print_doc(doc: Option<Doc>) -> Printer {
    let Some(doc) = doc else {
        return pure("");
    };

    flat(doc.lines.into_iter().map(|line| {
        let spelled = match line.is_empty() {
            true => "---".to_string(),
            false => format!("--- {line}"),
        };
        flat([pure(spelled), hard_line()])
    }))
}

/// A character literal as written, see [`visible`], and one the compiler built in its canonical spelling: the five escapes by their spellings, any other character no reader sees by its braced escape, anything else verbatim — shared by the expression and match-pattern positions.
fn print_char_literal(literal: CharLit) -> Printer {
    if let Some(written) = literal.written.text() {
        return pure(format!("'{}'", visible(written)));
    }
    let escaped = match literal.value {
        '\'' => "\\'".to_string(),
        '\\' => "\\\\".to_string(),
        '\n' => "\\n".to_string(),
        '\t' => "\\t".to_string(),
        '\r' => "\\r".to_string(),
        hidden if unseen(hidden) => braced_escape(hidden),
        character => character.to_string(),
    };
    pure(format!("'{escaped}'"))
}

/// A literal's text as it was written, but for a character no reader sees, which takes its escape — a tab and a carriage return their named ones, any other its braced one: the formatter keeps the spelling an author chose, an escape among it, and never leaves a character that prints as nothing where the reader cannot see it. A backslash that stood for itself before such a character is written as its escape, or it would take the one that follows it.
fn visible(written: &str) -> String {
    let mut spelled = String::with_capacity(written.len());
    // Whether the last character is a backslash that no other escapes.
    let mut open = false;
    for character in written.chars() {
        let escape = match character {
            '\t' => Some("\\t".to_string()),
            '\r' => Some("\\r".to_string()),
            hidden if unseen(hidden) => Some(braced_escape(hidden)),
            _ => None,
        };
        match escape {
            Some(escape) => {
                if open {
                    spelled.push('\\');
                }
                spelled.push_str(&escape);
                open = false;
            }
            None => {
                spelled.push(character);
                open = character == '\\' && !open;
            }
        }
    }

    spelled
}

/// A scalar as `\u{…}`, for a character a literal cannot show — what [`unseen`] reads as printing as nothing, a control, a format character such as a zero-width joiner or a direction override, white space other than a blank: written verbatim it is a byte no reader sees, and the escape is the only spelling of it that survives a reading.
fn braced_escape(character: char) -> String {
    format!("\\u{{{:X}}}", u32::from(character))
}

fn print_pub(vis_pub: bool) -> Printer {
    if vis_pub {
        lead(&[Keyword::Pub])
    } else {
        pure("")
    }
}

fn print_group_item(item: &GroupItem) -> String {
    match item {
        GroupItem::Mod(s) => format!("{} {s}", Keyword::Mod.spelling()),
        GroupItem::Let(s) => format!("{} {s}", Keyword::Let.spelling()),
        GroupItem::Both(s) => s.to_string(),
    }
}

fn print_wire_type(type_: WireType) -> Printer {
    match type_ {
        WireType::List(leaf) | WireType::Option(leaf) => flat([
            word(type_.word()),
            pure("("),
            word(WireType::from(leaf).word()),
            pure(")"),
        ]),
        _ => word(type_.word()),
    }
}

// A result as the surface spells it, which is the shape `WireResults` already decides: nothing is `{}`, one is the bare type forwarded through, and several are the tuple type the guest projects by — each field labelled, because a tuple's labels are part of its identity and dropping one would print a different type from the one declared.
fn print_wire_results(results: &WireResults) -> Printer {
    match results.shape() {
        ResultShape::Unit => pure("{}"),
        ResultShape::Single(type_) => print_wire_type(type_),
        ResultShape::Record(fields) => listed(
            "{",
            fields
                .into_iter()
                .map(|(label, type_)| {
                    flat([pure(label.to_string()), pure(": "), print_wire_type(type_)])
                })
                .collect(),
            "}",
        ),
    }
}

/// A row's signature as its declaration writes it after the name: the operand list, empty or not, and what the call answers.
pub fn print_wire_signature(signature: &WireSignature) -> Printer {
    flat([
        listed(
            "(",
            signature
                .params
                .iter()
                .copied()
                .map(print_wire_type)
                .collect(),
            ")",
        ),
        pure(" -> "),
        match &signature.returns {
            WireReturn::Answers(results) => print_wire_results(results),
            WireReturn::Never => word(NEVER),
        },
    ])
}

/// What a dialect's printer lays out beyond the forms both dialects write: a hook for each production its grammar has of its own ([`Grammar`](crate::Grammar)) — an operand, a binder's decorator, a declaration's head — and none of them in a program, whose tree holds no form of Curios/Core.
trait Layout: Dialect {
    /// What a render of this dialect is told beside the tree it prints.
    type Options: Copy;

    /// An operand only this dialect writes, followed by `suffix`, the call chain and the marks after it.
    fn form(printer: TreePrinter<Self>, form: Self::Form, suffix: Printer) -> Printer;

    /// A pattern only this dialect writes.
    fn pattern_form(printer: TreePrinter<Self>, form: Self::PatternForm) -> Printer;

    /// Whether `form` prints as one indivisible piece, as a name does.
    fn form_is_atom(form: &Self::Form) -> bool;

    /// Whether a call chain may follow `form` as it stands, where the parentheses that close it bind no tighter than the chain.
    fn takes_suffix(form: &Self::Form) -> bool;

    /// A binder's word under the decorator before it, which states the rest of the label Core keeps for the binder: beside the word, which it is read with.
    fn bound(printer: TreePrinter<Self>, fields: Self::Fields, word: Printer) -> Printer;

    /// A declaration under the decorator its head states, before its declaring word or the `and` of a group's later member.
    fn headed(printer: TreePrinter<Self>, head: &Self::Head, member: Printer) -> Printer;

    /// The name a declaration declares, after its declaring word.
    fn declared(head: &Self::Head, label: Label) -> Printer;

    /// The sort a nominal declaration's head lands in.
    fn result_sort(printer: TreePrinter<Self>, sort: Term<Self>) -> Printer;
}

impl Layout for Program {
    type Options = ();

    fn form(_: TreePrinter<Self>, form: Self::Form, _: Printer) -> Printer {
        match form {}
    }

    fn pattern_form(_: TreePrinter<Self>, form: Self::PatternForm) -> Printer {
        match form {}
    }

    fn form_is_atom(form: &Self::Form) -> bool {
        match *form {}
    }

    fn takes_suffix(form: &Self::Form) -> bool {
        match *form {}
    }

    fn bound(_: TreePrinter<Self>, (): (), word: Printer) -> Printer {
        word
    }

    fn headed(_: TreePrinter<Self>, _: &(), member: Printer) -> Printer {
        member
    }

    fn declared(_: &(), label: Label) -> Printer {
        pure(label.to_string())
    }

    fn result_sort(printer: TreePrinter<Self>, sort: Term) -> Printer {
        printer.term(sort)
    }
}

/// The printer of a tree of the dialect `D`, the one every text of the surface grammar is laid out by: a program's, which the formatter writes a file in and a report's term is translated to, Curios/Core's, and a shown term's. It holds what a render of `D` is told beside the tree, and learns nothing while printing.
struct TreePrinter<D: Layout> {
    options: D::Options,
    /// How much of a match one line keeps: a file's format's, where the formatter prints, and the default everywhere else.
    flat_match: FlatMatch,
    /// The root every intrinsic node of the tree is written under ([`Quoted`]), the one an entry is handed.
    sys: &'static str,
}

impl<D: Layout> Clone for TreePrinter<D> {
    fn clone(&self) -> Self {
        *self
    }
}

impl<D: Layout> Copy for TreePrinter<D> {}

/// The printer of a program a file is formatted as, keeping what `flat_match` says of a match on one line, and writing each intrinsic under `sys`.
fn program(flat_match: FlatMatch, sys: &'static str) -> TreePrinter<Program> {
    TreePrinter {
        options: (),
        flat_match,
        sys,
    }
}

impl<D: Layout> TreePrinter<D> {
    /// Simple entries pack together; spreads and structured expressions stand apart in a broken layout. Packed literals always retain their outer group as a break opportunity for enclosing expressions; a plain list of atoms packs directly from its opener.
    fn wrapped_list(self, open: &'static str, entries: Vec<ListEntry<D>>) -> Printer {
        if entries.is_empty() {
            return flat([pure(open), indent(ends()), pure("]")]);
        }
        let last = entries.len() - 1;
        let items = entries
            .into_iter()
            .enumerate()
            .map(|(index, entry)| {
                let (printer, compact) = match entry {
                    ListEntry::Elem(term) => {
                        let compact = is_atom(&term)
                            || match term.as_subterm() {
                                Subterm::Literal(Literal::List(entries)) => {
                                    D::sugared(entries).is_empty()
                                }
                                Subterm::Literal(Literal::Bytes(segments)) => segments.is_empty(),
                                Subterm::Tuple(Tuple { fields }) => fields.is_empty(),
                                _ => false,
                            };
                        (self.term(term), compact)
                    }
                    ListEntry::Spread(term) => (flat([pure(".."), self.term(term)]), false),
                };
                FillItem {
                    printer: if index == last {
                        printer
                    } else {
                        flat([printer, pure(",")])
                    },
                    compact,
                }
            })
            .collect::<Vec<_>>();
        let structured = items.iter().any(|item| !item.compact);
        let grouped = open != "[" || structured;
        let body = flat([
            pure(open),
            indent(flat([
                if grouped { soft_line() } else { flat([]) },
                if open == "[" || structured {
                    flow(items)
                } else {
                    fill(items.into_iter().map(|item| item.printer))
                },
                ends(),
            ])),
            pure("]"),
        ]);
        if grouped { group(body) } else { body }
    }

    /// The one shape every call takes: flat when it fits, otherwise the head on its own line and each argument on its own, with the closing bracket *riding* the last one — except that a call whose last argument carries a break of its own, with nothing but atoms before it, hands its break to that argument: `Str/flatten([` on the head's line, the elements one level in, and `])` riding the last; `List/map(names, (name) =>` on the head's line and the body one level in below it.
    ///
    /// The hug is bounded by what the leading arguments can do. An unbounded trailing-lambda hug would make the layout depend on the *kind* of the final argument, and a leading argument that then broke — a lambda too wide for the line, a `let` in a nested call — would strand the block after its own closing bracket. Atoms cannot break, so a hugged argument's opener is always on the head's line, and that argument's own group is the only decision the call makes; a call led by anything else keeps the one shape.
    ///
    /// It is `listed` minus two things: no trailing comma, and no break before the closer. The last argument already ends the call, and saying so with `,` and a lone `)` spends two lines on punctuation.
    ///
    /// A head under two or more argument lists over an atom is [`TreePrinter::curried_call`]'s: the lists are one call's arguments written apart, and decided apart they leave `)(` mid-line with an argument hanging below it.
    fn riding_call(self, head: Term<D>, arguments: Vec<Argument<D>>, suffix: Printer) -> Printer {
        if matches!(head.as_subterm(), Subterm::Apply(_)) && is_atom(chain_base(&head)) {
            return self.curried_call(head, arguments, suffix);
        }
        self.suffix_head(head, flat([self.argument_list(arguments), suffix]))
    }

    /// One argument list as [`TreePrinter::riding_call`] writes it: hugging its last argument where [`hugs`] says so, and otherwise flat when it fits, its arguments one per line with the closer riding the last when it does not.
    fn argument_list(self, arguments: Vec<Argument<D>>) -> Printer {
        let hugged = hugs(&arguments);
        let items = arguments
            .into_iter()
            .map(|argument| self.argument(argument))
            .collect::<Vec<_>>();
        match hugged {
            true => unbroken(items),
            false => group(argument_lines(items)),
        }
    }

    /// A curried call, `h(a)(b)(c)` over an atom `h`, laid out as the call its arguments would make written in one list, `)(` standing where a comma would, but for the first list, which hugs the head. Flat when the chain fits; otherwise `h(a)(` stands on the head's line, the first list a group of its own that breaks inside only where it cannot fit there, and each later list's arguments go one level in, one per line, every closer riding its list's last argument and the next opener riding that closer, whatever follows the chain riding the last. The chain hugs its last argument where that call would: where the argument carries a break of its own and every argument before it, in every list, is an atom, all of its lists then written on the head's line. Each inner application leaves its source marks where the nested printing would, its start before the head and its end after its own list, so a comment meets the same token boundaries.
    fn curried_call(self, head: Term<D>, arguments: Vec<Argument<D>>, suffix: Printer) -> Printer {
        // Innermost list first once reversed; the outermost list's end is already in `suffix`, which the caller marked.
        let mut lists = vec![(arguments, None)];
        let mut starts = Vec::new();
        let mut current = head;
        while let Subterm::Apply(Apply { head, arguments }) = current.as_subterm() {
            let span = current.span().map(|span| (span.start, span.end));
            starts.extend(span.map(|(start, _)| start));
            lists.push((arguments.clone(), span.map(|(_, end)| end)));
            current = head.clone();
        }
        lists.reverse();
        let marked = |end: Option<usize>| end.map_or_else(|| flat([]), reached);
        let hugged = lists.split_last().is_some_and(|((last, _), earlier)| {
            hugs(last)
                && earlier
                    .iter()
                    .all(|(arguments, _)| arguments.iter().all(|argument| is_atom(&argument.term)))
        });
        if hugged {
            let written = lists
                .into_iter()
                .map(|(arguments, end)| {
                    let items = arguments
                        .into_iter()
                        .map(|argument| self.argument(argument))
                        .collect();
                    flat([unbroken(items), marked(end)])
                })
                .collect::<Vec<_>>();
            return flat([
                flat(starts.into_iter().map(reached)),
                self.suffix_head(current, flat([flat(written), suffix])),
            ]);
        }
        let mut lists = lists.into_iter();
        let (first, first_end) = lists.next().expect("a chain has a first list");
        // Ungrouped, so every break of a later list is the chain's own.
        let later = lists
            .map(|(arguments, end)| {
                let items = arguments
                    .into_iter()
                    .map(|argument| self.argument(argument))
                    .collect();
                flat([argument_lines(items), marked(end)])
            })
            .collect::<Vec<_>>();
        group(flat([
            flat(starts.into_iter().map(reached)),
            self.suffix_head(
                current,
                flat([self.argument_list(first), marked(first_end)]),
            ),
            flat(later),
            suffix,
        ]))
    }

    /// A body that rides its introducer — ` => body`, ` = body` — inline when it fits, on the next line one level deeper when it does not.
    fn attached_body(self, introducer: &'static str, body: Term<D>) -> Printer {
        group(flat([
            pure(introducer),
            indent(flat([line(), self.body(body)])),
        ]))
    }

    /// [`TreePrinter::attached_body`] for a value, which is a term and never a chain.
    fn attached_value(self, introducer: &'static str, value: Term<D>) -> Printer {
        group(flat([
            pure(introducer),
            indent(flat([line(), self.term(value)])),
        ]))
    }

    /// One argument of an application, under the mark it was written with.
    fn argument(self, argument: Argument<D>) -> Printer {
        flat([print_plicity(argument.plicity), self.term(argument.term)])
    }

    /// One Π-binder, as in a function type: its mark, then the member as it is written.
    fn func_type_param(self, param: FuncTypeParam<D>) -> Printer {
        flat([
            print_plicity(param.plicity),
            self.member(param.binder, param.type_),
        ])
    }

    /// A member as it is written: what stands in its name's place and its type, `label: type` or `_: type`, or its type alone.
    fn member(self, binder: Option<Slot<D>>, type_: Term<D>) -> Printer {
        let typed = self.term(type_);
        match binder {
            Some(slot) => flat([self.slot(slot), pure(": "), typed]),
            None => typed,
        }
    }

    /// One member of a definition telescope (`let`, `satisfy`): its mark, then the binder with its type, or a premise's type alone.
    fn func_sugar_param(self, param: FuncSugarParam<D>) -> Printer {
        let plicity = param.plicity();
        let member = match param {
            FuncSugarParam::Bound { binder, type_, .. } => {
                flat([self.pattern(binder), pure(": "), self.term(type_)])
            }
            FuncSugarParam::Premise(type_) => self.term(type_),
        };
        flat([print_plicity(plicity), member])
    }

    /// A tuple-literal / struct-literal field: positional, `label = value`, or the definition sugar `label(params) => value` re-sugared from the retained parameter list.
    fn tuple_field(self, field: TupleField<D>) -> Printer {
        match (
            field.label.map(D::into_sugared),
            field.func_params.map(D::into_sugared),
        ) {
            (Some(label), Some(params)) => flat([
                pure(label),
                listed(
                    "(",
                    params
                        .into_iter()
                        .map(|param| self.func_pattern_param(param))
                        .collect(),
                    ")",
                ),
                self.attached_body(" =>", field.value),
            ]),
            (Some(label), None) => flat([pure(label), self.attached_value(" =", field.value)]),
            (None, _) => self.term(field.value),
        }
    }

    /// A struct-literal entry: a `use <term>` fill, or a field, plain or under `@`.
    fn struct_entry(self, entry: StructLitEntry<D>) -> Printer {
        match entry {
            StructLitEntry::Field(field) => self.tuple_field(field),
            StructLitEntry::Implicit(field) => {
                flat([pure("@"), self.tuple_field(D::into_sugared(field))])
            }
            StructLitEntry::Use(term) => {
                flat([lead(&[Keyword::Use]), self.term(D::into_sugared(term))])
            }
        }
    }

    /// One lambda parameter, which the definition sugar `label(params) => value` writes too: its plicity mark (`@`/`use`), the binder pattern, and its optional domain annotation. A lambda's `use` member is `use _`, the wildcard holding its place.
    fn func_pattern_param(self, param: FuncParam<D>) -> Printer {
        let FuncParam {
            plicity,
            pattern,
            annotation,
        } = param;
        let bound = match D::into_statement(annotation) {
            Some(ty) => flat([self.pattern(pattern), pure(": "), self.term(ty)]),
            None => self.pattern(pattern),
        };
        flat([print_plicity(plicity), bound])
    }

    /// One entry of a family's index telescope, as it is written: `label : type`, `_ : type`, or the type alone.
    fn index(self, (binder, ty): InductIndex<D>) -> Printer {
        self.member(binder, ty)
    }

    /// A Σ-type / struct field: positional, `label : type`, or the signature sugar `label(params) -> type` re-sugared from the retained parameter list.
    fn field(self, param: TupleTypeParam<D>) -> Printer {
        match (param.binder, param.func_params.map(D::into_sugared)) {
            (Some(slot), Some(params)) => flat([
                self.slot(slot),
                listed(
                    "(",
                    params
                        .into_iter()
                        .map(|param| self.func_type_param(param))
                        .collect(),
                    ")",
                ),
                pure(" -> "),
                self.term(param.type_),
            ]),
            (binder, _) => self.member(binder, param.type_),
        }
    }

    /// A written literal, as written.
    fn literal(self, literal: Literal<D>) -> Printer {
        match literal {
            Literal::Bool(false) => keyword(Keyword::False),
            Literal::Bool(true) => keyword(Keyword::True),
            Literal::Flt(value) => print_flt(value),
            // Entries are comma-delimited, so an operand is an ordinary term needing no parenthesization — a constant atom is a numeral term and prints as written. An empty segment list prints `0x[]` on its own.
            Literal::Bytes(segments) => {
                let entries = segments
                    .into_iter()
                    .map(|segment| match segment {
                        BytesSegment::Atom(operand) => ListEntry::Elem(operand),
                        BytesSegment::Spread(operand) => {
                            ListEntry::Spread(D::into_sugared(operand))
                        }
                    })
                    .collect();
                self.wrapped_list("0x[", entries)
            }
            Literal::List(entries) => self.wrapped_list("[", D::into_sugared(entries)),
        }
    }

    /// An intrinsic as core's one table writes it ([`intrinsic_form`]), through the translation a report's term is written by. A `/sys` declaration is the only place a text-stage intrinsic node exists, and a handle the host minted is one no source spells, shown by its token.
    fn intrinsic(self, leave: D::Leave, intrinsic: Intrinsic<D>) -> Printer {
        // A `/sys` declaration's body is the operation over its own parameters, the proof among them: it reads by the operator or the bare call a program writes.
        match intrinsic_form(intrinsic, |_| false) {
            IntrinsicForm::Handle(token) => pure(format!("Handle({token})")),
            form => self.term(
                written_intrinsic(leave, form, &Quoted { sys: self.sys })
                    .expect("a quoted form is written whole"),
            ),
        }
    }

    /// A term: in a program a block stands here only as a function of none applied to none, the one spelling a program has for a block where it reads a term.
    fn term(self, term: Term<D>) -> Printer {
        match !D::CHAINS_ANYWHERE && matches!(term.as_subterm(), Subterm::Let(_)) {
            true => flat([
                pure("(() =>"),
                indent(flat([hard_line(), self.body(term), ends()])),
                pure(")()"),
            ]),
            false => self.body(term),
        }
    }

    /// A body: a term, or a `let` chain written as it stands.
    fn body(self, term: Term<D>) -> Printer {
        self.term_followed(term, flat([]))
    }

    /// A postfix chain stays inside its head's layout decision: a ladder that fits only before its call breaks its arms first. Source marks still end each term before its suffix, so following the original sees the same token boundaries.
    fn term_followed(self, term: Term<D>, suffix: Printer) -> Printer {
        // The whole of what the printer tells a formatter's renderer: where the term's own text begins and ends in the source. The renderer follows the source by itself and needs neither to place a comment; they are where it picks the text up again past a literal this printer spells another way than it was written — see `Printer::Mark`. Outside a format run both emit nothing.
        // With room to recurse: a term a report prints is as deep as the reduction that built it, a type a recursion nested once a step among them.
        recurse(|| match term.span().map(|span| (span.start, span.end)) {
            Some((start, end)) => flat([
                reached(start),
                self.term_inner(term, flat([reached(end), suffix])),
            ]),
            None => self.term_inner(term, suffix),
        })
    }

    /// The parentheses the grammar demands and the tree does not record. An infix operand parenthesizes when its own operator binds looser than its position requires — the exact mirror of `op_precedence`'s climb, with the right operand one level up for left-associativity — and any whole-term form (a binding, a lambda, an arrow) parenthesizes unconditionally, since the operand grammar cannot produce it bare. A `match` does not, headed or not: `end` closes it, so it is an atom and prints bare in every position.
    fn operand(self, term: Term<D>, min_prec: u8) -> Printer {
        let parenthesized = match term.as_subterm() {
            Subterm::Infix(infix) => op_precedence(D::sugared(infix).op) < min_prec,
            Subterm::Let(_) | Subterm::FuncType(_) | Subterm::Func(_) => true,
            _ => false,
        };
        match (
            parenthesized,
            D::CHAINS_ANYWHERE && matches!(term.as_subterm(), Subterm::Let(_)),
        ) {
            // A `let` ends its own line, so parenthesized it opens a block: one level in after the parenthesis, as a broken call's arguments stand, the closer riding its last line.
            (true, true) => flat([
                pure("("),
                indent(flat([hard_line(), self.term(term), ends()])),
                pure(")"),
            ]),
            (true, false) => flat([pure("("), self.term(term), indent(ends()), pure(")")]),
            (false, _) => self.term(term),
        }
    }

    /// [`TreePrinter::operand`] for the head of an application, projection, or bang — a position above every operator, so any infix parenthesizes. A numeric literal parenthesizes too: `(1).0` must not reprint as the float literal `1.0`.
    fn suffix_head(self, term: Term<D>, suffix: Printer) -> Printer {
        match term.as_subterm() {
            Subterm::NumLit(_) | Subterm::Literal(Literal::Flt(_)) => flat([
                pure("("),
                self.term(term),
                indent(ends()),
                pure(")"),
                suffix,
            ]),
            Subterm::Apply(_)
            | Subterm::Proj(_)
            | Subterm::Bang(_)
            | Subterm::Match(_)
            | Subterm::HeadlessMatch(_) => self.term_followed(term, suffix),
            // A decorator takes the call chain after its operand, so under a suffix a decorated head is parenthesized: `(#{…} f)(x)` states the head's fields, where `#{…} f(x)` states the call's.
            Subterm::Form(form) if !D::takes_suffix(form) => flat([
                pure("("),
                self.term(term),
                indent(ends()),
                pure(")"),
                suffix,
            ]),
            _ => flat([self.operand(term, u8::MAX), suffix]),
        }
    }

    fn term_inner(self, term: Term<D>, suffix: Printer) -> Printer {
        // Where a name was written, which a page asks the lowering about instead of resolving the text again.
        let written = term.span().map(|span| span.start..span.end);
        let body = match term.into_subterm() {
            Subterm::Type => keyword(Keyword::Type),
            Subterm::Prop => keyword(Keyword::Prop),
            Subterm::Sort => keyword(Keyword::Sort),
            Subterm::Literal(literal) => self.literal(literal),
            Subterm::Intrinsic(intrinsic) => {
                self.intrinsic(D::leave_of(&intrinsic), D::into_sugared(intrinsic))
            }
            Subterm::Name(name) => match written {
                Some(written) => named_at(name.join(), written),
                None => named(name.join()),
            },
            // Both spell `?`: the written/desugared distinction matters to zonk's reporting, not to how the term reads.
            Subterm::Hole(_) | Subterm::Goal(_) => pure("?"),
            Subterm::Held(_) => pure("_"),
            // Never parsed: the witness lowering mints it, and a `satisfy` prints its `{ .. }` from the declaration, not from here.
            Subterm::Derive(_) => pure("derive"),
            Subterm::ProofLiteral(literal) => match D::into_sugared(literal) {
                ProofLiteral::Char(character) => print_char_literal(character),
                ProofLiteral::Str(literal) => print_string_literal(&literal),
            },
            // A function type's parameters break as a `let`'s, its `-> output` measured with them ([`TreePrinter::signature`]).
            Subterm::FuncType(FuncType { params, output }) => {
                let items = params
                    .into_iter()
                    .map(|param| self.func_type_param(param))
                    .collect::<Vec<_>>();
                match items.is_empty() {
                    true => flat([pure("()"), pure(" -> "), self.term(output)]),
                    false => group(flat([telescope(items), pure(" -> "), self.term(output)])),
                }
            }
            // A lambda's parameters break as a `let`'s, and its body rides its arrow: inline when it fits, on the next line one level deeper when it does not — the corpus writes `(x, acc) => f(x)` inline.
            Subterm::Func(Func { params, body }) => {
                let items = params
                    .into_iter()
                    .map(|param| self.func_pattern_param(param))
                    .collect::<Vec<_>>();
                let params = match items.is_empty() {
                    true => pure("()"),
                    false => group(telescope(items)),
                };
                flat([params, self.attached_body(" =>", body)])
            }
            Subterm::Apply(Apply { head, arguments }) => {
                return self.riding_call(head, arguments, suffix);
            }
            Subterm::TupleType(TupleType { fields }) => listed(
                "{",
                fields.into_iter().map(|field| self.field(field)).collect(),
                "}",
            ),
            Subterm::Form(form) => return D::form(self, form, suffix),
            Subterm::Tuple(Tuple { fields }) => {
                if fields.len() == 1 {
                    let field = fields
                        .into_iter()
                        .next()
                        .expect("a tuple of one field holds it");
                    // A tuple of one field takes its comma, labeled or not: `(x)` is a parenthesized term.
                    flat([
                        pure("("),
                        self.tuple_field(field),
                        pure(","),
                        indent(ends()),
                        pure(")"),
                    ])
                } else {
                    listed(
                        "(",
                        fields
                            .into_iter()
                            .map(|field| self.tuple_field(field))
                            .collect(),
                        ")",
                    )
                }
            }
            Subterm::Proj(Proj { head, field }) => {
                let field = match field {
                    Field::Index(index) => format!(".{index}"),
                    Field::Label(label) => format!(".{}", D::sugared(&label)),
                };
                return self.suffix_head(head, flat([pure(field), suffix]));
            }
            Subterm::StructLit(StructLit {
                head,
                params,
                spread,
                entries,
            }) => flat([
                pure(head.join()),
                match params {
                    None => pure(""),
                    Some(params) => listed(
                        "(",
                        params
                            .into_iter()
                            .map(|argument| self.argument(argument))
                            .collect(),
                        ")",
                    ),
                },
                pure(" "),
                listed_block(
                    "{",
                    spread
                        .map(|base| flat([pure(".."), self.term(D::into_sugared(base))]))
                        .into_iter()
                        .chain(entries.into_iter().map(|entry| self.struct_entry(entry)))
                        .collect(),
                    "}",
                ),
            ]),
            // An arm ladder is width-adaptive: `match carry | true => 0x[1] | false => 0x[] end` is how the corpus writes a two-arm decision and how it reads best, and forcing every one of them onto five lines would make a proof-heavy module half again as tall as it was written.
            //
            // Two ladders are broken regardless of width, by [`is_ladder`]. Laid out at a width, a ladder stays on one line only within its printer's [`FlatMatch`], its span and its arms, and one with guards after an arm's patterns never does: they stand between a pattern and its body, crowding a line however short the line is. Arms sit at the ladder's own column when broken, never indented, so `| pattern =>` and the `end` that closes it line up.
            Subterm::Match(Match { head, arms }) => {
                let forced = arms.len() > self.flat_match.arms()
                    || arms.iter().map(|arm| &arm.body).any(is_ladder);
                let separator = match forced {
                    true => hard_line,
                    false => line,
                };
                let crowded = arms.iter().any(|arm| !arm.guards.is_empty());
                let within = match crowded {
                    true => 0,
                    false => self.flat_match.width(),
                };
                return group_within(
                    within,
                    flat([
                        lead(&[Keyword::Match]),
                        self.term(head),
                        flat(
                            arms.into_iter()
                                .map(|arm| {
                                    flat([
                                        separator(),
                                        group(flat([
                                            pure("| "),
                                            self.alternatives(
                                                arm.first,
                                                arm.others.into_iter().map(D::into_sugared),
                                            ),
                                            self.guards(
                                                arm.guards.into_iter().map(D::into_sugared),
                                            ),
                                        ])),
                                        self.attached_body(" =>", arm.body),
                                    ])
                                })
                                .collect::<Vec<_>>(),
                        ),
                        separator(),
                        keyword(Keyword::End),
                        suffix,
                    ]),
                );
            }
            // A match with no head lays its arms out as a headed one does, its first guard where a headed arm's patterns stand.
            Subterm::HeadlessMatch(headless) => {
                let HeadlessMatch { arms, default } = D::into_sugared(headless);
                let forced = arms.len() + 1 > self.flat_match.arms()
                    || std::iter::once(&default)
                        .chain(arms.iter().map(|arm| &arm.body))
                        .any(is_ladder);
                let separator = match forced {
                    true => hard_line,
                    false => line,
                };
                return group_within(
                    self.flat_match.width(),
                    flat([
                        keyword(Keyword::Match),
                        flat(
                            arms.into_iter()
                                .map(|HeadlessArm { guards, body }| {
                                    let mut guards = guards.into_iter();
                                    let first = guards
                                        .next()
                                        .expect("an arm of a match with no head writes a guard");
                                    flat([
                                        separator(),
                                        group(flat([
                                            pure("| "),
                                            self.guard(first),
                                            self.guards(guards),
                                        ])),
                                        self.attached_body(" =>", body),
                                    ])
                                })
                                .collect::<Vec<_>>(),
                        ),
                        separator(),
                        pure("| _"),
                        self.attached_body(" =>", default),
                        separator(),
                        keyword(Keyword::End),
                        suffix,
                    ]),
                );
            }
            Subterm::Let(Let { groups, tail }) => {
                let statements = groups
                    .into_iter()
                    .map(|group| {
                        let mut parts = Vec::new();
                        for (index, member) in group.members.into_iter().enumerate() {
                            let head = match index {
                                0 => Keyword::Let,
                                _ => {
                                    parts.push(hard_line());
                                    Keyword::And
                                }
                            };
                            parts.extend([
                                lead(&[head]),
                                self.pattern(member.binder),
                                self.let_signature(member.signature, false),
                            ]);
                        }
                        parts.extend([pure(";"), hard_line()]);
                        flat(parts)
                    })
                    .collect::<Vec<_>>();
                // In a program a block written as the tail of another reads as its statements continuing, which lowers to the same nesting. Where a chain stands wherever a term does a run of statements is one block, so a tail that is a block of its own is an operand.
                let tail = match D::CHAINS_ANYWHERE && matches!(tail.as_subterm(), Subterm::Let(_))
                {
                    true => self.operand(tail, 0),
                    false => self.body(tail),
                };
                flat(statements.into_iter().chain([tail]))
            }
            Subterm::Bang(term) => {
                return self.suffix_head(D::into_sugared(term), flat([pure("!"), suffix]));
            }
            // An overflowing operator chain breaks with the operator leading the continuation line.
            Subterm::Infix(infix) => {
                let Infix { op, left, right } = D::into_sugared(infix);
                let precedence = op_precedence(op);
                group(flat([
                    self.operand(left, precedence),
                    indent(flat([
                        line(),
                        pure(format!("{} ", op.symbol())),
                        self.operand(right, precedence + 1),
                    ])),
                ]))
            }
            Subterm::NumLit(numeral) => pure(spelled_numeral(&numeral)),
        };
        flat([body, suffix])
    }

    /// A `let` signature and body. `top` selects the corpus's top-level shape — the body *always* on the next line after `=` — while a local binding's body rides the `=` inline when it fits.
    fn let_signature(self, signature: LetSignature<D>, top: bool) -> Printer {
        // A top-level definition's body is a body, and so is a function's; a local value is a term.
        let bound = |body: Term<D>, function: bool| match (top, function) {
            (true, true) => flat([pure(" =>"), hard_line(), indent(self.body(body))]),
            (true, false) => flat([pure(" ="), hard_line(), indent(self.body(body))]),
            (false, true) => self.attached_body(" =>", body),
            (false, false) => self.attached_value(" =", body),
        };
        match signature {
            LetSignature::Name { type_, body } => flat([
                match D::into_statement(type_) {
                    Some(type_) => flat([pure(": "), self.term(type_)]),
                    None => pure(""),
                },
                bound(body, false),
            ]),
            // The parameter list and the `-> output` share **one** group, so what is measured is the whole signature rather than the parameters alone. Measured apart, parameters that fit on their own stay flat and leave the return type to break — which puts the `{` of a tuple type at the end of a long line and its `}` alone with the `=`. Together, the parameters break first and the return type, now starting a fresh line, fits beside the arrow. Should it still not fit, its own group breaks then, which is the right order of concessions.
            LetSignature::Func(function) => {
                let FuncSignature {
                    params,
                    output,
                    body,
                } = D::into_sugared(function);
                let signature = self.signature(params, output);
                flat([signature, bound(body, true)])
            }
            LetSignature::Lambda(lambda) => {
                let LambdaSignature {
                    params,
                    output,
                    body,
                } = D::into_sugared(lambda);
                let signature = self.lambda_signature(params, output);
                flat([signature, bound(body, true)])
            }
        }
    }

    /// A local function's parameters as a lambda writes them, and the `-> output` where it states one, in the one group [`TreePrinter::signature`] measures a stated function's in.
    fn lambda_signature(self, params: Vec<FuncParam<D>>, output: Option<Term<D>>) -> Printer {
        let items = params
            .into_iter()
            .map(|param| self.func_pattern_param(param))
            .collect::<Vec<_>>();
        let output = match output {
            Some(output) => flat([pure(" -> "), self.term(output)]),
            None => flat([]),
        };
        match items.is_empty() {
            true => flat([pure("()"), output]),
            false => group(flat([telescope(items), output])),
        }
    }

    /// A definition's parameters and the `-> output` after them, in the one group [`TreePrinter::let_signature`] measures them in.
    fn signature(self, params: Vec<FuncSugarParam<D>>, output: Term<D>) -> Printer {
        let items = params
            .into_iter()
            .map(|param| self.func_sugar_param(param))
            .collect::<Vec<_>>();
        match items.is_empty() {
            true => flat([pure("()"), pure(" -> "), self.term(output)]),
            false => group(flat([telescope(items), pure(" -> "), self.term(output)])),
        }
    }

    fn top_test(self, test: TopTest<D>) -> Printer {
        D::headed(
            self,
            &test.core,
            flat([
                lead(&[Keyword::Test]),
                D::declared(&test.core, test.label),
                pure(" =>"),
                hard_line(),
                indent(flat([self.body(test.body), ends()])),
                pure(";"),
            ]),
        )
    }

    /// One member of a `let` group under `keyword`, `let` for the first and `and` for a later one: its body, and not the `;` the group owes.
    fn let_member(self, item: TopLet<D>, words: &[Keyword]) -> Printer {
        flat([
            print_doc(item.doc),
            D::headed(
                self,
                &item.core,
                flat([
                    // `pub` precedes `and`, which is the spelling the grammar accepts and the one the `induct` group beside this already emits. Reversed, a `pub` member of a group would print as `and pub f` and not reparse, and the formatter's verify gate would refuse the file rather than write it.
                    print_pub(item.vis_pub),
                    lead(words),
                    D::declared(&item.core, item.label),
                    self.let_signature(item.signature, true),
                ]),
            ),
        ])
    }

    fn top_let(self, items: Vec<TopLet<D>>) -> Printer {
        let mut iter = items.into_iter();
        let first = iter.next().expect("a `let` item has a member");
        let rest = iter
            .map(|item| flat([hard_line(), self.let_member(item, &[Keyword::And])]))
            .collect::<Vec<_>>();

        flat([
            self.let_member(first, &[Keyword::Let]),
            flat(rest),
            // Only the last body ends the item: a comment written under an earlier one stands above the `and` that follows it.
            indent(ends()),
            pure(";"),
        ])
    }

    fn top_foreign(self, item: TopForeign<D>) -> Printer {
        flat([
            print_doc(item.doc),
            D::headed(
                self,
                &item.core,
                flat([
                    print_pub(item.vis_pub),
                    lead(&[Keyword::Foreign]),
                    D::declared(&item.core, item.label),
                    print_wire_signature(&item.signature),
                    pure(";"),
                ]),
            ),
        ])
    }

    /// A case's payload binders, each under its mark.
    fn payload(self, payload: Vec<CasePayloadParam<D>>) -> Printer {
        let items = payload
            .into_iter()
            .map(|param| {
                flat([
                    print_plicity(param.plicity),
                    self.member(param.binder, param.type_),
                ])
            })
            .collect();
        listed("(", items, ")")
    }

    /// A case's target: the indices it pins, after its payload.
    fn target(self, target: Option<Vec<Term<D>>>) -> Printer {
        match target {
            Some(exprs) => flat([
                pure(": "),
                listed(
                    "(",
                    exprs.into_iter().map(|expr| self.term(expr)).collect(),
                    ")",
                ),
            ]),
            None => pure(""),
        }
    }

    /// A constructor on a line of its own behind its bar, written as a [`part`], its documentation comment above it and no part of it.
    fn top_induct_case(self, case: TopCase<D>) -> Printer {
        flat([
            hard_line(),
            print_doc(case.doc),
            part(flat([
                pure("| "),
                pure(case.label.to_string()),
                self.payload(case.payload),
                self.target(case.target),
            ])),
        ])
    }

    fn top_induct_params(self, params: Vec<FuncTypeParam<D>>) -> Printer {
        if params.is_empty() {
            return pure("");
        }

        group(telescope(
            params
                .into_iter()
                .map(|param| self.func_type_param(param))
                .collect(),
        ))
    }

    /// The head's arity after the name: the (mandatory) result sort, preceded by an index telescope when the inductive is indexed. `: Sort` for a plain type, `: (indices) -> Sort` for an indexed one — the spellings `parse_induct_arity` accepts, so a printed declaration round-trips.
    fn top_induct_arity(
        self,
        indices: Vec<InductIndex<D>>,
        rep_pub: bool,
        result_sort: Term<D>,
    ) -> Printer {
        if indices.is_empty() {
            return flat([
                pure(": "),
                print_pub(rep_pub),
                D::result_sort(self, result_sort),
            ]);
        }

        flat([
            pure(": "),
            listed(
                "(",
                indices.into_iter().map(|index| self.index(index)).collect(),
                ")",
            ),
            pure(" -> "),
            print_pub(rep_pub),
            D::result_sort(self, result_sort),
        ])
    }

    /// One member of an `induct` group under its keyword: `induct` for the first, `and` for a later one.
    fn induct_member(self, item: TopInduct<D>, words: &[Keyword]) -> Printer {
        flat([
            print_doc(item.doc),
            D::headed(
                self,
                &item.core,
                flat([
                    print_pub(item.vis_pub),
                    lead(words),
                    D::declared(&item.core, item.label),
                    self.top_induct_params(item.params),
                    self.top_induct_arity(item.indices, item.rep_pub, item.result_sort),
                    flat(
                        item.cases
                            .into_iter()
                            .map(|case| self.top_induct_case(case))
                            .collect::<Vec<_>>(),
                    ),
                ]),
            ),
        ])
    }

    fn top_induct(self, group: Vec<TopInduct<D>>) -> Printer {
        let mut iter = group.into_iter();
        let first = iter.next().expect("an `induct` item has a member");
        let rest = iter
            .map(|item| flat([hard_line(), self.induct_member(item, &[Keyword::And])]))
            .collect::<Vec<_>>();

        flat([
            self.induct_member(first, &[Keyword::Induct]),
            flat(rest),
            hard_line(),
            keyword(Keyword::End),
        ])
    }

    /// A `struct` item: one structure, or a group joined by `and`.
    fn top_struct(self, items: Vec<TopStruct<D>>) -> Printer {
        let mut iter = items.into_iter();
        let mut first = iter.next().expect("a `struct` item has a member");
        let rest = iter
            .map(|mut item| {
                flat([
                    hard_line(),
                    print_doc(item.doc.take()),
                    self.struct_member(item, &[Keyword::And]),
                ])
            })
            .collect::<Vec<_>>();
        flat([
            print_doc(first.doc.take()),
            self.struct_member(first, &[Keyword::Struct]),
            flat(rest),
        ])
    }

    fn struct_member(self, item: TopStruct<D>, words: &[Keyword]) -> Printer {
        D::headed(
            self,
            &item.core,
            flat([
                print_pub(item.vis_pub),
                lead(words),
                D::declared(&item.core, item.label),
                self.top_induct_params(item.params),
                pure(": "),
                print_pub(item.rep_pub),
                D::result_sort(self, item.result_sort),
                pure(" "),
                listed_hard(
                    "{",
                    item.fields
                        .into_iter()
                        .map(|field| self.struct_field(field))
                        .collect(),
                    "}",
                ),
            ]),
        )
    }

    /// A struct field: its documentation comment, then the Σ-type field, written as a [`part`].
    fn struct_field(self, field: StructField<D>) -> Printer {
        flat([
            print_doc(field.doc),
            part(flat([
                print_plicity(field.plicity),
                self.field(field.param),
            ])),
        ])
    }

    /// A concept field as written: a superclass as `use T`, by the word a later field reads it by where Curios/Core names one, `use w: T`, and a method by its name and type, sugar included.
    fn concept_field_written(self, field: ConceptField<D>) -> Printer {
        let edge = field.is_super();
        let ConceptField {
            binder,
            func_params,
            type_,
            ..
        } = field;
        let Some(slot) = binder else {
            return flat([lead(&[Keyword::Use]), self.term(type_)]);
        };
        let word = self.slot(slot);
        // A superclass edge is a `use` member: the mark and its type, and no label but the word Curios/Core reads it by.
        if edge {
            return flat([lead(&[Keyword::Use]), word, pure(": "), self.term(type_)]);
        }
        match func_params.map(D::into_sugared) {
            // A method's parameters break as a `let`'s, its `-> type` measured with them ([`TreePrinter::signature`]).
            Some(params) => {
                let items = params
                    .into_iter()
                    .map(|param| self.func_type_param(param))
                    .collect::<Vec<_>>();
                match items.is_empty() {
                    true => flat([word, pure("()"), pure(" -> "), self.term(type_)]),
                    false => flat([
                        word,
                        group(flat([telescope(items), pure(" -> "), self.term(type_)])),
                    ]),
                }
            }
            None => flat([word, pure(": "), self.term(type_)]),
        }
    }

    /// A concept field: its documentation comment, then the field, written as a [`part`].
    fn concept_field(self, mut field: ConceptField<D>) -> Printer {
        flat([
            print_doc(field.doc.take()),
            part(self.concept_field_written(field)),
        ])
    }

    /// A `concept` item: one concept, or a group joined by `and`, printed as a `struct` group is.
    fn top_concept(self, items: Vec<TopConcept<D>>) -> Printer {
        let mut iter = items.into_iter();
        let mut first = iter.next().expect("a `concept` item has a member");
        let rest = iter
            .map(|mut item| {
                flat([
                    hard_line(),
                    print_doc(item.doc.take()),
                    self.concept_member(item, &[Keyword::And]),
                ])
            })
            .collect::<Vec<_>>();
        flat([
            print_doc(first.doc.take()),
            self.concept_member(first, &[Keyword::Concept]),
            flat(rest),
        ])
    }

    fn concept_member(self, item: TopConcept<D>, words: &[Keyword]) -> Printer {
        D::headed(
            self,
            &item.core,
            flat([
                print_pub(item.vis_pub),
                lead(words),
                D::declared(&item.core, item.label),
                self.top_induct_params(item.params),
                pure(": "),
                print_pub(item.rep_pub),
                D::result_sort(self, item.result_sort),
                pure(" "),
                listed_hard(
                    "{",
                    item.fields
                        .into_iter()
                        .map(|field| self.concept_field(field))
                        .collect(),
                    "}",
                ),
            ]),
        )
    }
}

/// A dialect that writes Curios/Core's forms over its own terms: a declaration under its decorator and its absolute name, a case under its decorator, and an operand under a decorator, a witness by its identity and an intrinsic node by its variant.
trait CoreWritten: Layout + Dialect<Head = CoreHead<Self>, Fields = Vec<DecoratorField<Self>>> {
    /// The form of Curios/Core `form` is, where it is one.
    fn as_core(form: &Self::Form) -> Option<&CoreForm<Self>>;

    /// Whether a render under `options` writes a decorator above its operand where the two do not fit their line, as a text is written, rather than beside it, as a sentence quotes one.
    fn decorators_above(options: Self::Options) -> bool;
}

/// Whether `term` is what a decorator takes bare: an applied atom — a primary with its call chain — which every form is but a binding, a lambda, an arrow, an operator, a decorated term and the text stage's intrinsic node, each parenthesized under it.
fn decorates_bare<D: CoreWritten>(term: &Term<D>) -> bool {
    match term.as_subterm() {
        Subterm::Let(_)
        | Subterm::Func(_)
        | Subterm::FuncType(_)
        | Subterm::Infix(_)
        | Subterm::Intrinsic(_) => false,
        Subterm::Form(form) => D::form_is_atom(form),
        _ => true,
    }
}

/// Whether `sort` is what a head's sort is written as bare: `Type` or `Prop`, under a decorator or not.
fn sort_written_bare<D: CoreWritten>(sort: &Term<D>) -> bool {
    let bare = |term: &Term<D>| matches!(term.as_subterm(), Subterm::Type | Subterm::Prop);
    let decorated = match sort.as_subterm() {
        Subterm::Form(form) => match D::as_core(form) {
            Some(CoreForm::Decorated(Decorated {
                operand: Operand::Term(term),
                ..
            })) => bare(term),
            _ => false,
        },
        _ => false,
    };

    bare(sort) || decorated
}

/// Whether a form of Curios/Core prints as one indivisible piece: all but a decorated term.
fn core_form_is_atom<D: Dialect>(form: &CoreForm<D>) -> bool {
    !matches!(form, CoreForm::Decorated(_))
}

/// Whether a call chain may follow a form of Curios/Core as it stands: an intrinsic written with no operand list would take a call's arguments as its own.
fn core_takes_suffix<D: Dialect>(form: &CoreForm<D>) -> bool {
    match form {
        CoreForm::Decorated(_) => false,
        CoreForm::Witness(_) => true,
        CoreForm::Intrinsic(CoreIntrinsic { operands, .. }) => operands.is_some(),
    }
}

/// Curios/Core's forms: an operand under a decorator, a witness by its identity, an intrinsic node by its variant, and the decorator before a declaration and a case, with each declaration named by its absolute name ([`CoreText`]). A file is laid out as a text, each decorator above what it decorates where the two do not fit their line.
impl Layout for CoreText {
    type Options = ();

    fn form(printer: TreePrinter<Self>, form: CoreForm, suffix: Printer) -> Printer {
        flat([printer.core_form(form), suffix])
    }

    fn pattern_form(printer: TreePrinter<Self>, form: CoreIntrinsic) -> Printer {
        printer.core_form(CoreForm::Intrinsic(form))
    }

    fn form_is_atom(form: &CoreForm) -> bool {
        core_form_is_atom(form)
    }

    fn takes_suffix(form: &CoreForm) -> bool {
        core_takes_suffix(form)
    }

    fn bound(printer: TreePrinter<Self>, fields: Vec<DecoratorField>, word: Printer) -> Printer {
        printer.beside(fields, word)
    }

    fn headed(printer: TreePrinter<Self>, head: &CoreHead, member: Printer) -> Printer {
        printer.decorated(head.fields.clone(), member)
    }

    fn declared(head: &CoreHead, _: Label) -> Printer {
        pure(head.name.faithful().to_string())
    }

    fn result_sort(printer: TreePrinter<Self>, sort: Term<CoreText>) -> Printer {
        printer.core_result_sort(sort)
    }
}

impl CoreWritten for CoreText {
    fn as_core(form: &CoreForm) -> Option<&CoreForm> {
        Some(form)
    }

    fn decorators_above((): ()) -> bool {
        true
    }
}

/// What a render of a shown term is told.
#[derive(Clone, Copy)]
pub struct ShownOptions {
    /// Whether a decorator stands above its operand where the two do not fit their line, as a dump written as a text has it, or beside it, as a refusal quoted in a sentence does.
    pub decorators_above: bool,
}

/// A shown term's forms: Curios/Core's, and the ones only a bounded print or a reader's spelling writes ([`Shown`]).
impl Layout for Shown {
    type Options = ShownOptions;

    fn pattern_form(printer: TreePrinter<Self>, form: CoreIntrinsic<Shown>) -> Printer {
        printer.core_form(CoreForm::Intrinsic(form))
    }

    fn form(printer: TreePrinter<Self>, form: ShownForm, suffix: Printer) -> Printer {
        let written = match form {
            ShownForm::Core(form) => printer.core_form(form),
            ShownForm::Elided => pure(ELIDED),
            ShownForm::Spelled(text) => pure(text),
            ShownForm::Metavar { id, spine } if spine.is_empty() => pure(format!("?{id}")),
            ShownForm::Metavar { id, spine } => flat([
                pure(format!("?{id}[")),
                sep_flat(
                    spine
                        .into_iter()
                        .map(|entry| printer.term(entry))
                        .collect::<Vec<_>>(),
                    || pure(", "),
                ),
                pure("]"),
            ]),
            ShownForm::Ascribed { term, type_ } => listed(
                "(",
                vec![flat([printer.term(term), pure(": "), printer.term(type_)])],
                ")",
            ),
        };
        flat([written, suffix])
    }

    fn form_is_atom(form: &ShownForm) -> bool {
        match form {
            ShownForm::Core(form) => core_form_is_atom(form),
            ShownForm::Elided
            | ShownForm::Spelled(_)
            | ShownForm::Metavar { .. }
            | ShownForm::Ascribed { .. } => true,
        }
    }

    fn takes_suffix(form: &ShownForm) -> bool {
        match form {
            ShownForm::Core(form) => core_takes_suffix(form),
            ShownForm::Elided
            | ShownForm::Spelled(_)
            | ShownForm::Metavar { .. }
            | ShownForm::Ascribed { .. } => true,
        }
    }

    fn bound(
        printer: TreePrinter<Self>,
        fields: Vec<DecoratorField<Shown>>,
        word: Printer,
    ) -> Printer {
        printer.beside(fields, word)
    }

    fn headed(printer: TreePrinter<Self>, head: &CoreHead<Shown>, member: Printer) -> Printer {
        printer.decorated(head.fields.clone(), member)
    }

    fn declared(head: &CoreHead<Shown>, _: Label) -> Printer {
        pure(head.name.faithful().to_string())
    }

    fn result_sort(printer: TreePrinter<Self>, sort: Term<Shown>) -> Printer {
        printer.core_result_sort(sort)
    }
}

impl CoreWritten for Shown {
    fn as_core(form: &ShownForm) -> Option<&CoreForm<Shown>> {
        match form {
            ShownForm::Core(form) => Some(form),
            ShownForm::Elided
            | ShownForm::Spelled(_)
            | ShownForm::Metavar { .. }
            | ShownForm::Ascribed { .. } => None,
        }
    }

    fn decorators_above(options: ShownOptions) -> bool {
        options.decorators_above
    }
}

impl<D: CoreWritten> TreePrinter<D> {
    /// A form of Curios/Core: an operand under its decorator, parenthesized where it is larger than an applied atom, a witness by its identity, an intrinsic node by its variant over its operands.
    fn core_form(self, form: CoreForm<D>) -> Printer {
        match form {
            CoreForm::Decorated(Decorated { fields, operand }) => {
                let operand = match operand {
                    Operand::Placeholder => pure("_"),
                    Operand::Metavar => pure("?"),
                    Operand::Term(term) => match decorates_bare(&term) {
                        true => self.term(term),
                        false => flat([pure("("), self.term(term), indent(ends()), pure(")")]),
                    },
                };
                self.decorated(fields, operand)
            }
            CoreForm::Witness(id) => pure(id.to_string()),
            CoreForm::Intrinsic(CoreIntrinsic { variant, operands }) => flat([
                pure(format!("#{variant}")),
                match operands {
                    Some(operands) => listed(
                        "(",
                        operands
                            .into_iter()
                            .map(|operand| self.value(operand))
                            .collect(),
                        ")",
                    ),
                    None => pure(""),
                },
            ]),
        }
    }

    /// The sort a head lands in: bare where it is a sort, and between parentheses otherwise, where a name would read the field block after it as a literal of its own.
    fn core_result_sort(self, sort: Term<D>) -> Printer {
        match sort_written_bare(&sort) {
            true => self.term(sort),
            false => flat([pure("("), self.term(sort), indent(ends()), pure(")")]),
        }
    }

    /// `node` under a decorator written beside it whatever its line holds: a binder's, whose word the decorator is read with.
    fn beside(self, fields: Vec<DecoratorField<D>>, node: Printer) -> Printer {
        match fields.is_empty() {
            true => node,
            false => flat([self.decorator_fields("#{", fields), pure(" "), node]),
        }
    }

    /// `node` under a decorator setting each of `fields`, or `node` alone where it sets none: where the render writes decorators above, the two on the line they are reached on where they fit it whole and otherwise the decorator on a line of its own and `node` on the line beneath it, and beside it otherwise.
    fn decorated(self, fields: Vec<DecoratorField<D>>, node: Printer) -> Printer {
        if fields.is_empty() {
            return node;
        }
        let decorator = self.decorator_fields("#{", fields);

        match D::decorators_above(self.options) {
            true => own_line_if_broken(flat([decorator, line(), node])),
            false => flat([decorator, pure(" "), node]),
        }
    }

    /// `fields` after `open` and before the brace that closes them, each `label = value`.
    fn decorator_fields(self, open: &'static str, fields: Vec<DecoratorField<D>>) -> Printer {
        listed(
            open,
            fields
                .into_iter()
                .map(|DecoratorField { label, value }| {
                    flat([pure(label.to_string()), pure(" = "), self.value(value)])
                })
                .collect(),
            "}",
        )
    }

    /// What a decorator's field holds and an intrinsic takes: a term, fields between braces, a list of values, the root module, a text, a variant holding fields, a level, or a constraint between two.
    fn value(self, value: CoreValue<D>) -> Printer {
        match value {
            CoreValue::Term(term) => self.term(term),
            CoreValue::Fields(fields) => self.decorator_fields("{", fields),
            CoreValue::List(entries) => listed(
                "[",
                entries.into_iter().map(|value| self.value(value)).collect(),
                "]",
            ),
            CoreValue::Text(text) => print_string_literal(&text),
            CoreValue::Variant { name, fields } => listed_block(
                format!("{name} {{"),
                fields
                    .into_iter()
                    .map(|DecoratorField { label, value }| {
                        flat([pure(label.to_string()), pure(" = "), self.value(value)])
                    })
                    .collect(),
                "}",
            ),
            CoreValue::Level(parts) => pure(level_parts_text(&parts)),
            CoreValue::Constraint { lower, upper } => pure(format!(
                "{} <= {}",
                level_parts_text(&lower),
                level_parts_text(&upper)
            )),
        }
    }

    /// One item of Curios/Core: a group of definitions, the first under `let` and a later one after `and`, closed by the `;` the last owes; a nominal group, each form under its own word and a later one after `and` too, a family closed by its own `end`; a foreign row; or a test. A group's members stand a line apart.
    fn core_item(self, item: CoreItem<D>) -> Printer {
        let words = |own: Keyword, index: usize| match index {
            0 => vec![own],
            _ => vec![Keyword::And, own],
        };
        let members: Vec<Printer> = match item {
            CoreItem::Lets(members) => {
                let last = members.len() - 1;
                members
                    .into_iter()
                    .enumerate()
                    .map(|(index, member)| {
                        let words = match index {
                            0 => [Keyword::Let],
                            _ => [Keyword::And],
                        };
                        let member = self.let_member(member, &words);
                        match index == last {
                            true => flat([member, indent(ends()), pure(";")]),
                            false => member,
                        }
                    })
                    .collect()
            }
            CoreItem::Nominals(CoreNominals::Induct(forms)) => forms
                .into_iter()
                .enumerate()
                .map(|(index, form)| {
                    flat([
                        self.induct_member(form, &words(Keyword::Induct, index)),
                        hard_line(),
                        keyword(Keyword::End),
                    ])
                })
                .collect(),
            CoreItem::Nominals(CoreNominals::Struct(forms)) => forms
                .into_iter()
                .enumerate()
                .map(|(index, mut form)| {
                    flat([
                        print_doc(form.doc.take()),
                        self.struct_member(form, &words(Keyword::Struct, index)),
                    ])
                })
                .collect(),
            CoreItem::Nominals(CoreNominals::Concept(forms)) => forms
                .into_iter()
                .enumerate()
                .map(|(index, mut form)| {
                    flat([
                        print_doc(form.doc.take()),
                        self.concept_member(form, &words(Keyword::Concept, index)),
                    ])
                })
                .collect(),
            CoreItem::Foreign(item) => return self.top_foreign(item),
            CoreItem::Test(item) => return self.top_test(item),
        };

        let mut parts = Vec::new();
        for (index, member) in members.into_iter().enumerate() {
            if index > 0 {
                parts.push(hard_line());
            }
            parts.push(member);
        }
        flat(parts)
    }

    /// The term a program closes with, and the type it states on the line beneath it.
    fn core_entry(self, entry: CoreEntry<D>) -> Printer {
        match entry.type_ {
            Some(type_) => flat([
                self.body(entry.body),
                hard_line(),
                pure(": "),
                self.term(type_),
            ]),
            None => self.body(entry.body),
        }
    }
}

/// The printer of Curios/Core, keeping what `flat_match` says of a match on one line, and writing each intrinsic under `sys`.
fn core_text(flat_match: FlatMatch, sys: &'static str) -> TreePrinter<CoreText> {
    TreePrinter {
        options: (),
        flat_match,
        sys,
    }
}

/// One item of a `.crsc`, as the formatter writes it, keeping what `flat_match` says of a match on one line, each intrinsic under `sys`.
pub fn print_core_item(item: CoreItem, flat_match: FlatMatch, sys: &'static str) -> Printer {
    core_text(flat_match, sys).core_item(item)
}

/// The entry a `.crsc` closes with, as the formatter writes it, keeping what `flat_match` says of a match on one line, each intrinsic under `sys`.
pub fn print_core_entry(entry: CoreEntry, flat_match: FlatMatch, sys: &'static str) -> Printer {
    core_text(flat_match, sys).core_entry(entry)
}

/// A term of Curios/Core, as the formatter writes one, each intrinsic under `sys`.
pub fn print_core_term(term: Term<CoreText>, sys: &'static str) -> Printer {
    core_text(FlatMatch::DEFAULT, sys).term(term)
}

/// A program's whole term, keeping what `flat_match` says of a match on one line, each intrinsic under `sys`: a body, which writes a chain as it stands.
pub fn print_term(term: Term, flat_match: FlatMatch, sys: &'static str) -> Printer {
    program(flat_match, sys).body(term)
}

/// A tree of a program as it is printed back, unbounded and at the formatter's indent step, each intrinsic under the root the registry it was asked under mounts `/sys` at: what the program's dump at its first rung shows, what a report names a row by, and what a suite reads back to hold a print to its parse. A view, as a spelled term is ([`Spelled`](crate::Spelled)), so each render builds the printer anew from the tree it borrows.
pub struct Printed<'t, T> {
    tree: &'t T,
    sys: &'static str,
}

impl Term {
    /// This term as it is printed back under `syntax` ([`Printed`]).
    pub fn printed(&self, syntax: &SyntaxRegistry) -> Printed<'_, Self> {
        Printed {
            tree: self,
            sys: syntax.roots.sys,
        }
    }
}

impl Module {
    /// This module's items as they are printed back under `syntax` ([`Printed`]).
    pub fn printed(&self, syntax: &SyntaxRegistry) -> Printed<'_, Self> {
        Printed {
            tree: self,
            sys: syntax.roots.sys,
        }
    }
}

impl Entrypoint {
    /// This program as it is printed back under `syntax` ([`Printed`]): its items, then its tail on a line of its own, or its tail alone where it has none.
    pub fn printed(&self, syntax: &SyntaxRegistry) -> Printed<'_, Self> {
        Printed {
            tree: self,
            sys: syntax.roots.sys,
        }
    }
}

impl MatchPattern {
    /// This match-arm pattern as it is printed back under `syntax` ([`Printed`]).
    pub fn printed(&self, syntax: &SyntaxRegistry) -> Printed<'_, Self> {
        Printed {
            tree: self,
            sys: syntax.roots.sys,
        }
    }
}

impl fmt::Display for Printed<'_, Term> {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        run_printer(
            print_term(self.tree.clone(), FlatMatch::DEFAULT, self.sys),
            formatter,
            4,
        )
    }
}

impl fmt::Display for Printed<'_, Module> {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        run_printer(
            print_module_items(&self.tree.items, FlatMatch::DEFAULT, self.sys),
            formatter,
            4,
        )
    }
}

impl fmt::Display for Printed<'_, Entrypoint> {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        let Entrypoint { module, tail } = self.tree;
        let tail = print_term(tail.clone(), FlatMatch::DEFAULT, self.sys);
        let printer = match module.items.is_empty() {
            true => tail,
            false => flat([
                print_module_items(&module.items, FlatMatch::DEFAULT, self.sys),
                pure("\n"),
                tail,
            ]),
        };
        run_printer(printer, formatter, 4)
    }
}

impl fmt::Display for Printed<'_, MatchPattern> {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        run_printer(
            print_match_pattern(self.tree.clone(), self.sys),
            formatter,
            4,
        )
    }
}

/// A program's match-arm pattern alone, as a report names a row by it, each intrinsic under `sys`.
pub fn print_match_pattern(pattern: MatchPattern, sys: &'static str) -> Printer {
    program(FlatMatch::DEFAULT, sys).match_pattern(pattern)
}

/// A shown term, laid out as `options` say.
pub fn print_shown(term: Term<Shown>, options: ShownOptions, sys: &'static str) -> Printer {
    TreePrinter::<Shown> {
        options,
        flat_match: FlatMatch::DEFAULT,
        sys,
    }
    .term(term)
}

/// One item of a shown module, laid out as `options` say.
pub fn print_shown_item(
    item: CoreItem<Shown>,
    options: ShownOptions,
    sys: &'static str,
) -> Printer {
    TreePrinter::<Shown> {
        options,
        flat_match: FlatMatch::DEFAULT,
        sys,
    }
    .core_item(item)
}

/// The entry a shown program closes with, laid out as `options` say.
pub fn print_shown_entry(
    entry: CoreEntry<Shown>,
    options: ShownOptions,
    sys: &'static str,
) -> Printer {
    TreePrinter::<Shown> {
        options,
        flat_match: FlatMatch::DEFAULT,
        sys,
    }
    .core_entry(entry)
}

fn print_top_use(item: TopUse) -> Printer {
    let path = pure(item.name.join());

    match item.group {
        UseGroup::Named(items) => use_line(
            item.vis_pub,
            path,
            items
                .iter()
                .map(|item| pure(print_group_item(item)))
                .collect(),
        ),
        UseGroup::Glob => flat([
            print_pub(item.vis_pub),
            lead(&[Keyword::Use]),
            path,
            pure("/*"),
        ]),
    }
}

/// A `use` line naming what it brings in: its `pub`, the keyword, the path and the braced names.
///
/// Filled rather than `listed`, because an import is a run of short interchangeable names and not a structure. `listed` is a group, so a head too wide for one line would put every name on a line of its own. The names wrap like prose instead, and each carries its own comma so the fill only ever inserts the gap.
fn use_line(vis_pub: bool, path: Printer, names: Vec<Printer>) -> Printer {
    flat([
        print_pub(vis_pub),
        lead(&[Keyword::Use]),
        path,
        filled("/{", names, "}"),
    ])
}

fn print_top_mod(item: &TopMod, flat_match: FlatMatch, sys: &'static str) -> Printer {
    match &item.module {
        None => flat([
            print_doc(item.doc.clone()),
            print_pub(item.vis_pub),
            lead(&[Keyword::Mod]),
            pure(item.label.clone()),
        ]),
        Some(module) => flat([
            print_doc(item.doc.clone()),
            print_pub(item.vis_pub),
            lead(&[Keyword::Mod]),
            pure(item.label.clone()),
            pure(" {"),
            hard_line(),
            indent(flat([
                // With room to recurse: a module is written in a module as deep as its program nests them.
                recurse(|| print_module_items(&module.items, flat_match, sys)),
                ends(),
            ])),
            hard_line(),
            pure("}"),
        ]),
    }
}

/// How one module item is separated from the next, wherever a module is printed: a `use` following a `use` or a file-backed `mod` keeps the separation it was written with, closed up against it or a blank line apart, and everything else takes a blank line. `written_apart` is whether the source parts the two with a blank line, `None` where there is no source to read, and then the `use` closes up.
///
/// Which imports read as one paragraph is the author's to say: a facade's `mod x` and `use x/{…}` stack, and the file's imports that follow its last facade stand apart from it, which no rule over the two items alone can tell from the facade's own lines.
///
/// Shared with [`crate::format::emit`], which prints a *file*'s items, so the two cannot disagree about what a module looks like.
pub fn between_items(
    previous: Option<&TopItem>,
    next: &TopItem,
    written_apart: Option<bool>,
) -> Printer {
    let closes_up = match previous {
        None => return pure(""),
        Some(TopItem::Use(_)) => matches!(next, TopItem::Use(_)),
        // A *file-backed* `mod x` is one line of the same paragraph; an inline `mod x { … }` spans lines of its own, so what follows it starts a new one.
        Some(TopItem::Mod(previous)) => {
            previous.module.is_none() && matches!(next, TopItem::Use(_))
        }
        Some(_) => false,
    };
    match closes_up && written_apart != Some(true) {
        true => hard_line(),
        false => flat([hard_line(), hard_line()]),
    }
}

/// A module's items, each apart from the one before as [`between_items`] says, keeping what `flat_match` says of a match on one line, each intrinsic under `sys`.
pub fn print_module_items(items: &[TopItem], flat_match: FlatMatch, sys: &'static str) -> Printer {
    let mut parts = Vec::with_capacity(items.len() * 2);
    let mut previous: Option<&TopItem> = None;

    for item in items {
        parts.push(between_items(previous, item, None));
        parts.push(print_top_item(item, flat_match, sys));
        previous = Some(item);
    }

    flat(parts)
}

fn print_top_witness(printer: TreePrinter<Program>, items: Vec<TopWitness>) -> Printer {
    let mut iter = items.into_iter();
    let mut first = iter.next().expect("a `satisfy` item has a member");
    let rest = iter
        .map(|mut item| {
            flat([
                hard_line(),
                print_doc(item.doc.take()),
                print_witness_member(printer, item, &[Keyword::And]),
            ])
        })
        .collect::<Vec<_>>();

    flat([
        print_doc(first.doc.take()),
        print_witness_member(printer, first, &[Keyword::Satisfy]),
        flat(rest),
    ])
}

/// A witness's telescope and the application it concludes, in **one** group, as a `let`'s parameters share one with its `-> output` and for its reason. Measured apart, a telescope that fits on its own stays flat and leaves the application to break, which stacks the concept's arguments at the body's indent with the `) {` that tells the two apart riding the last of them. Together, the telescope breaks first and the application, now starting a fresh line, fits beside the arrow.
fn witness_signature(params: Vec<Printer>, app: Printer) -> Printer {
    match params.is_empty() {
        true => app,
        false => group(flat([telescope(params), pure(" -> "), app])),
    }
}

/// The concept application a witness concludes: the concept's name, then its argument list where one was written.
fn witnessed(
    printer: TreePrinter<Program>,
    concept: &Name,
    args: Option<Vec<Argument>>,
) -> Printer {
    // A name as a term's is, so a page links the concept a witness satisfies by what the lowering resolved it to.
    let concept = match concept.span() {
        Some(span) => named_at(concept.join(), span.start..span.end),
        None => named(concept.join()),
    };
    match args {
        None => concept,
        Some(args) => flat([
            concept,
            listed(
                "(",
                args.into_iter()
                    .map(|argument| printer.argument(argument))
                    .collect(),
                ")",
            ),
        ]),
    }
}

fn print_witness_member(
    printer: TreePrinter<Program>,
    item: TopWitness,
    words: &[Keyword],
) -> Printer {
    let params = item
        .params
        .into_iter()
        .map(|param| printer.func_sugar_param(param))
        .collect();
    let app = witnessed(printer, &item.concept, item.args);

    // A derived witness's block holds `..` alone, on a line of its own as a lone entry is, and with no comma since it is none.
    let body = match item.body {
        Some(entries) => flat([
            pure(" "),
            listed_hard(
                "{",
                entries
                    .into_iter()
                    .map(|entry| print_witness_entry(printer, entry))
                    .collect(),
                "}",
            ),
        ]),
        None => flat([
            pure(" {"),
            indent(flat([hard_line(), pure(".."), ends()])),
            hard_line(),
            pure("}"),
        ]),
    };

    flat([lead(words), witness_signature(params, app), body])
}

/// A witness-body entry, which is an implementation field — `label = value`, or the definition sugar `label(params) => value` re-sugared from the retained parameter list.
fn print_witness_entry(printer: TreePrinter<Program>, field: WitnessField) -> Printer {
    match field.func_params {
        Some(params) => flat([
            pure(field.label.to_string()),
            listed(
                "(",
                params
                    .into_iter()
                    .map(|param| printer.func_pattern_param(param))
                    .collect(),
                ")",
            ),
            printer.attached_body(" =>", field.value),
        ]),
        None => flat([
            pure(field.label.to_string()),
            printer.attached_value(" =", field.value),
        ]),
    }
}

/// A module's item, keeping what `flat_match` says of a match on one line.
pub fn print_top_item(item: &TopItem, flat_match: FlatMatch, sys: &'static str) -> Printer {
    let printer = program(flat_match, sys);
    match item {
        TopItem::Mod(m) => print_top_mod(m, flat_match, sys),
        TopItem::Use(u) => print_top_use(u.clone()),
        TopItem::Let(l) => printer.top_let(l.clone()),
        TopItem::Induct(group) => printer.top_induct(group.clone()),
        TopItem::Struct(s) => printer.top_struct(s.clone()),
        TopItem::Concept(c) => printer.top_concept(c.clone()),
        TopItem::Witness(w) => print_top_witness(printer, w.clone()),
        TopItem::Foreign(f) => printer.top_foreign(f.clone()),
        TopItem::Test(t) => printer.top_test(t.clone()),
        // Verbatim: there is no tree to print, and the formatter never reaches here, since it refuses a module it could not read whole.
        TopItem::Broken(b) => pure(b.text().to_string()),
    }
}

// === Declaration heads ==========================================================
//
// What a page shows of a declaration: everything before its body, printed from the same tree and by the same printers the formatter uses, so a signature on a page is the signature in the file. Each takes a reference and clones what it prints, since the printers consume what they are handed and a record is built beside the tree rather than from it; and each that prints a term takes the root its intrinsics are written under.

/// The head of a `let` member: its visibility, name and signature, without the body.
pub fn print_let_head(item: &TopLet, sys: &'static str) -> Printer {
    let printer = program(FlatMatch::DEFAULT, sys);
    let signature = match &item.signature {
        LetSignature::Name {
            type_: Some(type_), ..
        } => flat([pure(": "), printer.term(type_.clone())]),
        LetSignature::Name { type_: None, .. } => pure(""),
        LetSignature::Func(FuncSignature { params, output, .. }) => {
            printer.signature(params.clone(), output.clone())
        }
        LetSignature::Lambda(LambdaSignature { params, output, .. }) => {
            printer.lambda_signature(params.clone(), output.clone())
        }
    };
    flat([
        print_pub(item.vis_pub),
        lead(&[Keyword::Let]),
        pure(item.label.to_string()),
        signature,
    ])
}

/// The head of an `induct` member: its visibility, name, parameters and arity, without the cases.
pub fn print_induct_head(item: &TopInduct, sys: &'static str) -> Printer {
    let printer = program(FlatMatch::DEFAULT, sys);
    flat([
        print_pub(item.vis_pub),
        lead(&[Keyword::Induct]),
        pure(item.label.to_string()),
        printer.top_induct_params(item.params.clone()),
        printer.top_induct_arity(item.indices.clone(), item.rep_pub, item.result_sort.clone()),
    ])
}

/// An `induct` member as a page shows it whole, as the formatter writes it with its documentation comments left out: its head, each constructor behind its bar written as a [`part`], and `end`.
pub fn print_induct_block(item: &TopInduct, sys: &'static str) -> Printer {
    let mut item = item.clone();
    item.doc = None;
    for case in &mut item.cases {
        case.doc = None;
    }

    flat([
        program(FlatMatch::DEFAULT, sys).induct_member(item, &[Keyword::Induct]),
        hard_line(),
        keyword(Keyword::End),
    ])
}

/// The head of a `struct` member: its visibility, name, parameters and sort, without the fields.
pub fn print_struct_head(item: &TopStruct, sys: &'static str) -> Printer {
    let printer = program(FlatMatch::DEFAULT, sys);
    flat([
        print_pub(item.vis_pub),
        lead(&[Keyword::Struct]),
        pure(item.label.to_string()),
        printer.top_induct_params(item.params.clone()),
        pure(": "),
        print_pub(item.rep_pub),
        printer.term(item.result_sort.clone()),
    ])
}

/// A `struct` member as a page shows it whole, as the formatter writes it with its documentation comments left out: its head and its fields, each written as a [`part`], in braces.
pub fn print_struct_block(item: &TopStruct, sys: &'static str) -> Printer {
    let mut item = item.clone();
    for field in &mut item.fields {
        field.doc = None;
    }

    program(FlatMatch::DEFAULT, sys).struct_member(item, &[Keyword::Struct])
}

/// A `concept` member as a page shows it whole, as the formatter writes it with its documentation comments left out: its head and its fields, each written as a [`part`] — a superclass as `use T`, a method as written, sugar included — in braces.
pub fn print_concept_block(item: &TopConcept, sys: &'static str) -> Printer {
    let mut item = item.clone();
    for field in &mut item.fields {
        field.doc = None;
    }

    program(FlatMatch::DEFAULT, sys).concept_member(item, &[Keyword::Concept])
}

/// The line by which a module exposes the member `name` of the declaration it writes `owner`, as the formatter writes a `pub use`, by the printer it writes one with: what a page shows of a constructor or a method a module exposes beside its owner, the owner and each member set apart as names.
pub fn print_exposure_head(owner: &str, name: &str) -> Printer {
    use_line(
        true,
        named(owner.to_string()),
        vec![named(name.to_string())],
    )
}

/// The head of a `satisfy` member: the keyword, its telescope and the concept application it witnesses, without the body.
pub fn print_witness_head(item: &TopWitness, sys: &'static str) -> Printer {
    let printer = program(FlatMatch::DEFAULT, sys);
    let params = item
        .params
        .iter()
        .cloned()
        .map(|param| printer.func_sugar_param(param))
        .collect();
    let app = witnessed(printer, &item.concept, item.args.clone());
    flat([lead(&[Keyword::Satisfy]), witness_signature(params, app)])
}

/// The head of a `test` declaration: the keyword and its name, without the body.
pub fn print_test_head(item: &TopTest) -> Printer {
    flat([lead(&[Keyword::Test]), pure(item.label.to_string())])
}

/// The head of a `foreign` declaration, which is the whole of it.
pub fn print_foreign_head(item: &TopForeign) -> Printer {
    flat([
        print_pub(item.vis_pub),
        lead(&[Keyword::Foreign]),
        pure(item.label.to_string()),
        print_wire_signature(&item.signature),
    ])
}
