//! The productions only Curios/Core has: an operand under a decorator and the values a decorator states, a witness named by its identity, an intrinsic node, a declaration named by its absolute name, and the file a `.crsc` is.
//!
//! **A file is items, then the entry a program closes with.** An item is one declaration, written as its own keyword writes it in a program, under a decorator that states what else Core holds of it. The entry states its type on the line beneath it, `: T`.

use {
    super::{
        DECLARATION_HAS_A_NAME, Grammar, parse_arrow, parse_atomic_term, parse_block_str,
        parse_concept_member, parse_def_member, parse_file_head, parse_identifier_raw, parse_label,
        parse_line_str, parse_literal, parse_name, parse_sort, parse_struct_member, parse_term,
        parse_terminator, parse_test_member, parse_top_induct_body, past_signature, undeclarable,
        with_span,
    },
    crate::{
        CoreEntry, CoreFile, CoreForeign, CoreForm, CoreHead, CoreIntrinsic, CoreItem, CoreText,
        CoreValue, Decorated, DecoratorField, Label, LevelPart, MatchPattern, Operand, Subterm,
        Term, parameter_index, parse_whitespace,
    },
    curios_common::{Authored, Keyword, Qualifier, Source, Span, is_identifier_char},
    curios_core::{Global, HeadKey, LevelHead, UniverseMetaId, UniverseParam, WitnessId},
    curios_parse::{
        Parsed, Parser, ParserError, ParserState, Ran, commit, decline_at, fail, fail_at,
        look_ahead, many0, not_ahead, placed, pure, run_parser, sep_by0_trailing, sep_by1_trailing,
        spanned, tagging, take_eof, take_exact, take_while,
    },
    std::{str::FromStr, sync::Arc},
};

impl Grammar for CoreText {
    const NAMES_WITNESSES: bool = true;

    fn parse_form<'a>(state: ParserState<'a>) -> Parsed<'a, Term<CoreText>> {
        parse_decorated(state)
    }

    fn parse_atom<'a>(state: ParserState<'a>) -> Parsed<'a, Term<CoreText>> {
        with_span(
            parse_witness_name
                .map(CoreForm::Witness)
                .or(parse_intrinsic.map(CoreForm::Intrinsic))
                .map(|form| Subterm::Form(form).into()),
        )
        .parse(state)
    }

    fn parse_result_sort<'a>(state: ParserState<'a>) -> Parsed<'a, Term<CoreText>> {
        // A sort the head lands in is a sort under its decorator, or a term between parentheses: bare, a name would read the field block after it as a literal of its own.
        with_span(
            parse_decorator
                .and(commit(parse_sort))
                .map(|(fields, term)| {
                    Subterm::Form(CoreForm::Decorated(Decorated {
                        fields,
                        operand: Operand::Term(term),
                    }))
                    .into()
                }),
        )
        .or(parse_sort)
        .or(parse_literal("(")
            .and_keep(parse_term)
            .and_drop(parse_literal(")")))
        .parse(state)
    }

    fn parse_fields<'a>(state: ParserState<'a>) -> Parsed<'a, Vec<DecoratorField>> {
        parse_decorator.or(pure(Vec::new())).parse(state)
    }

    // A dispatch's key no numeral spells, written as the value it is: `#Byte(65)`.
    fn parse_pattern_form<'a>(state: ParserState<'a>) -> Parsed<'a, MatchPattern<CoreText>> {
        parse_intrinsic.map(MatchPattern::Form).parse(state)
    }

    fn declaring<'a, T: 'a>(
        fields: Vec<DecoratorField>,
        rest: impl Parser<'a, T>,
    ) -> impl Parser<'a, ((CoreHead, Label), T)> {
        declaring_as(parse_declared_name, fields, rest)
    }
}

/// A declaration's head under `fields`, its name as `name` reads it, then `rest`.
fn declaring_as<'a, T: 'a>(
    name: impl Parser<'a, (Global, Label)>,
    fields: Vec<DecoratorField>,
    rest: impl Parser<'a, T>,
) -> impl Parser<'a, ((CoreHead, Label), T)> {
    move |state: ParserState<'a>| {
        name.flat_map(move |(name, label)| {
            let head = CoreHead { fields, name };
            tagging(Some(label.to_string()), rest).map(move |rest| ((head, label), rest))
        })
        .parse(state)
    }
}

/// `#{field = value, …} operand`, committed once `#{` is read: no other form begins with `#{`. The operand is an applied atom, so a decorator states the fields of one node and a second decorator on it is written in parentheses; it is `_` where the node is a variable no binder in the text binds or one a `share` named, and `?` where it is a metavariable.
fn parse_decorated<'a>(state: ParserState<'a>) -> Parsed<'a, Term<CoreText>> {
    with_span(
        parse_decorator
            .and(commit(parse_operand))
            .map(|(fields, operand)| {
                Subterm::Form(CoreForm::Decorated(Decorated { fields, operand })).into()
            }),
    )
    .parse(state)
}

/// What a decorator attaches to: `_`, a `_` that begins no longer name; `?`; or an applied atom.
fn parse_operand<'a>(state: ParserState<'a>) -> Parsed<'a, Operand> {
    parse_identifier_raw
        .and_then(|word: &str| match word {
            "_" => Ok(Operand::Placeholder),
            _ => Err("a placeholder is `_`"),
        })
        .and_drop(parse_whitespace)
        .or(parse_literal("?").map(|()| Operand::Metavar))
        .or(parse_atomic_term.map(Operand::Term))
        .parse(state)
}

/// `#{field = value, …}`, committed once `#{` is read: what a decorator states, before an operand, a declaration or a case.
fn parse_decorator<'a>(state: ParserState<'a>) -> Parsed<'a, Vec<DecoratorField>> {
    take_exact("#{")
        .and_drop(parse_whitespace)
        .and_keep(commit(parse_fields_until("}")))
        .parse(state)
}

/// The fields of a decorator or a struct value, then the brace that closes them.
fn parse_fields_until<'a>(close: &'static str) -> impl Parser<'a, Vec<DecoratorField>> {
    move |state: ParserState<'a>| {
        sep_by0_trailing(parse_decorator_field, || parse_literal(","))
            .and_drop(parse_literal(close))
            .parse(state)
    }
}

/// One field a decorator states, `label = value`, as a structure's literal states one: the `=` is guarded against `==` and `=>`, as a labelled field's is. A field that holds levels reads them by their own grammar, which no term shares: `level` one, `levels` a list of them, and `constraints` a list of inequalities between two.
fn parse_decorator_field<'a>(state: ParserState<'a>) -> Parsed<'a, DecoratorField> {
    parse_label
        .and_drop(field_equals)
        .flat_map(|label: Label| {
            let value = match label.as_str() {
                "level" => parse_level.boxed(),
                "levels" => parse_value_list(|| parse_level).boxed(),
                "constraints" => parse_value_list(|| parse_constraint).boxed(),
                _ => parse_value.boxed(),
            };
            commit(value).map(move |value| DecoratorField {
                label: label.clone(),
                value,
            })
        })
        .parse(state)
}

/// `[value, …]`, each read by `each`.
fn parse_value_list<'a, P: Parser<'a, CoreValue>>(
    each: impl Fn() -> P + Copy + 'a,
) -> impl Parser<'a, CoreValue> {
    move |state: ParserState<'a>| {
        parse_literal("[")
            .and_keep(commit(
                sep_by0_trailing(each, || parse_literal(",")).and_drop(parse_literal("]")),
            ))
            .map(CoreValue::List)
            .parse(state)
    }
}

/// A level: its one part, or the `max` of several, `max(u, v + 1)`.
fn parse_level<'a>(state: ParserState<'a>) -> Parsed<'a, CoreValue> {
    parse_level_parts.map(CoreValue::Level).parse(state)
}

/// The parts of a level, as [`parse_level`] reads them.
fn parse_level_parts<'a>(state: ParserState<'a>) -> Parsed<'a, Vec<LevelPart>> {
    take_exact("max")
        .and_drop(parse_literal("("))
        .and_keep(commit(
            sep_by1_trailing(|| parse_level_part, || parse_literal(","))
                .and_drop(parse_literal(")")),
        ))
        .or(parse_level_part.map(|part| vec![part]))
        .parse(state)
}

/// `lower <= upper`, a constraint between two levels.
fn parse_constraint<'a>(state: ParserState<'a>) -> Parsed<'a, CoreValue> {
    parse_level_parts
        .and_drop(parse_literal("<="))
        .and(commit(parse_level_parts))
        .map(|(lower, upper)| CoreValue::Constraint { lower, upper })
        .parse(state)
}

/// One part of a level: a constant, its numeral; or a head, a parameter's letter or an unsolved level `#{id = n} ?`, under its offset `+ n` where it has one.
fn parse_level_part<'a>(state: ParserState<'a>) -> Parsed<'a, LevelPart> {
    placed(
        parse_digits::<u32>
            .map(|offset| (None, offset))
            .or(parse_level_head
                .and_drop(parse_whitespace)
                .and(
                    parse_literal("+")
                        .and_keep(commit(parse_digits::<u32>))
                        .or(pure(0)),
                )
                .map(|(head, offset)| (Some(head), offset))),
    )
    .map(|(span, (head, offset))| LevelPart {
        head,
        offset,
        span: Some(span),
    })
    .and_drop(parse_whitespace)
    .parse(state)
}

/// A level's head: a parameter by its letter, `u`, or an unsolved level by its identity, `#{id = 4} ?`.
fn parse_level_head<'a>(state: ParserState<'a>) -> Parsed<'a, LevelHead> {
    parse_identifier_raw
        .and_then(|word: &str| match parameter_index(word) {
            Some(index) => Ok(LevelHead::Param(UniverseParam(index))),
            None => Err("a level parameter is a letter, `u` to `z`, numbered past `z`"),
        })
        .or(take_exact("#{")
            .and_drop(parse_whitespace)
            .and_drop(take_exact("id"))
            .and_drop(parse_whitespace)
            .and_drop(field_equals)
            .and_keep(commit(
                parse_digits::<usize>
                    .and_drop(parse_whitespace)
                    .and_drop(parse_literal("}"))
                    .and_drop(take_exact("?")),
            ))
            .map(|id| LevelHead::Meta(UniverseMetaId(id))))
        .parse(state)
}

/// The `=` between a field's label and its value.
fn field_equals<'a>(state: ParserState<'a>) -> Parsed<'a, ()> {
    not_ahead("==")
        .and_drop(not_ahead("=>"))
        .and_drop(take_exact("="))
        .and_drop(parse_whitespace)
        .parse(state)
}

/// What a field holds and an intrinsic takes: a struct value, where a `{` opens fields or closes at once; a list; the root module, a `/` that begins no path; a text; a variant holding fields; or a term.
fn parse_value<'a>(state: ParserState<'a>) -> Parsed<'a, CoreValue> {
    parse_struct_value
        .map(CoreValue::Fields)
        .or(parse_literal("[")
            .and_keep(commit(
                sep_by0_trailing(|| parse_value, || parse_literal(","))
                    .and_drop(parse_literal("]")),
            ))
            .map(CoreValue::List))
        // The block form is tried first, since its opener begins with the one-line form's.
        .or(parse_block_str.or(parse_line_str).map(CoreValue::Text))
        .or(parse_variant_value)
        .or(parse_term.map(CoreValue::Term))
        .parse(state)
}

/// `Word { label = value, … }`, a variant holding fields, told from a structure's literal by the labelled field after its brace, which no literal of Curios/Core writes, and committed there.
fn parse_variant_value<'a>(state: ParserState<'a>) -> Parsed<'a, CoreValue> {
    parse_label
        .and_drop(parse_literal("{"))
        .and_drop(look_ahead(parse_label.and_drop(field_equals)))
        .and(commit(parse_fields_until("}")))
        .map(|(name, fields)| CoreValue::Variant { name, fields })
        .parse(state)
}

/// `{label = value, …}` or `{}`, told from a tuple type by what follows the brace.
fn parse_struct_value<'a>(state: ParserState<'a>) -> Parsed<'a, Vec<DecoratorField>> {
    parse_literal("{")
        .and_drop(look_ahead(
            parse_literal("}").or(parse_label.and_drop(field_equals).map(|_| ())),
        ))
        .and_keep(commit(parse_fields_until("}")))
        .parse(state)
}

/// `#Variant` or `#Variant(operands)`, committed once `#` and a word are read: `#` and a brace is a decorator, and no operand of a program begins with `#`.
fn parse_intrinsic<'a>(state: ParserState<'a>) -> Parsed<'a, CoreIntrinsic> {
    take_exact("#")
        .and_keep(spanned(parse_identifier_raw).map(|(span, word)| Label::spanned(word, span)))
        .and(commit(
            take_exact("(")
                .and_drop(parse_whitespace)
                .and_keep(commit(
                    sep_by0_trailing(parse_value, || parse_literal(","))
                        .and_drop(parse_literal(")")),
                ))
                .map(Some)
                .or(parse_whitespace.map(|()| None)),
        ))
        .map(|(variant, operands)| CoreIntrinsic { variant, operands })
        .parse(state)
}

/// The words a witness key's intrinsic heads are spelled by.
const HEAD_WORDS: &[(&str, HeadKey)] = &[
    ("Nat", HeadKey::Nat),
    ("Byte", HeadKey::Byte),
    ("Int", HeadKey::Int),
    ("Flt", HeadKey::Flt),
    ("Bool", HeadKey::Bool),
    ("Bytes", HeadKey::Bytes),
    ("Handle", HeadKey::Handle),
    ("List", HeadKey::List),
    ("Latch", HeadKey::Latch),
    ("Box", HeadKey::Box),
    ("Io", HeadKey::Io),
];

/// A witness's name: its module's path, then `witness~` and its identity — the concept, the key's heads, and its place where it is not the first at them, `/m/witness~/C(K)#1` — or, for one spelling no key, its place, `/m/witness~3`. Committed once `witness~` is read.
fn parse_witness_name<'a>(state: ParserState<'a>) -> Parsed<'a, WitnessId> {
    parse_witness_module
        .flat_map(|module| commit(parse_witness_identity(module)).and_drop(parse_whitespace))
        .parse(state)
}

/// The witness `written` names, whole, as Curios/Core writes a witness's name, `/std/Nat/witness~/std/ops/Add(Nat)`: what a question asks a witness by, since no program writes a path to one. None where `written` is no witness's name.
pub fn witness_named(written: &str) -> Option<WitnessId> {
    run_parser(&Arc::new(Source::of(None, None, written)), |state| {
        parse_witness_name.and_drop(take_eof()).parse(state)
    })
    .ok()
    .map(|ran| ran.value)
}

/// The module a witness's name begins with, through its `witness~`.
fn parse_witness_module<'a>(state: ParserState<'a>) -> Parsed<'a, Qualifier> {
    take_exact("/")
        .and_keep(take_while(|character| {
            is_identifier_char(character) || character == '/'
        }))
        .and_then(|path: &str| {
            path.strip_suffix("witness")
                .filter(|module| module.is_empty() || module.ends_with('/'))
                .ok_or("not a witness's name")
        })
        .and_drop(take_exact("~"))
        .map(|module| {
            module
                .split('/')
                .filter(|segment| !segment.is_empty())
                .map(str::to_string)
                .collect::<Vec<_>>()
                .into()
        })
        .parse(state)
}

/// What follows a witness's `witness~`, under `module`.
fn parse_witness_identity<'a>(module: Qualifier) -> impl Parser<'a, WitnessId> {
    move |state: ParserState<'a>| {
        parse_digits::<u32>
            .map(move |place| WitnessId::Unspelled { module, place })
            .or(parse_absolute_path
                .and(
                    take_exact("(")
                        .and_drop(parse_whitespace)
                        .and_keep(sep_by1_trailing(parse_head_key, || parse_literal(",")))
                        .and_drop(take_exact(")")),
                )
                .and(take_exact("#").and_keep(parse_digits::<u32>).or(pure(0)))
                .map(move |((concept, heads), place)| WitnessId::Spelled {
                    concept,
                    key: heads.into(),
                    module,
                    place,
                }))
            .parse(state)
    }
}

/// A run of digits naming a number of `N`: a witness's place among its module's witnesses, a level's offset or an unsolved level's identity.
fn parse_digits<'a, N: FromStr + Clone + 'a>(state: ParserState<'a>) -> Parsed<'a, N> {
    take_while(|character: char| character.is_ascii_digit())
        .and_then(|digits: &str| digits.parse::<N>().map_err(|_| "expected: a numeral"))
        .parse(state)
}

/// `/a/b/c`, read raw.
fn parse_absolute_path<'a>(state: ParserState<'a>) -> Parsed<'a, Authored> {
    many0(|| take_exact("/").and_keep(parse_identifier_raw))
        .flat_map(
            |segments: Vec<&str>| match Authored::read(Qualifier::from(segments)) {
                Some(name) => pure(name).boxed(),
                None => fail("Expected an absolute path").boxed(),
            },
        )
        .parse(state)
}

/// One head of a witness's key: a nominal former by its path, an intrinsic carrier by its word, or a tuple type's shape, `{x: _, _}`.
fn parse_head_key<'a>(state: ParserState<'a>) -> Parsed<'a, HeadKey> {
    parse_absolute_path
        .and_drop(parse_whitespace)
        .map(|name| HeadKey::Nominal(Global::Authored(name)))
        .or(parse_identifier_raw
            .and_drop(parse_whitespace)
            .and_then(
                |word: &str| match HEAD_WORDS.iter().find(|(spelled, _)| *spelled == word) {
                    Some((_, head)) => Ok(head.clone()),
                    None => Err("not a key's head"),
                },
            ))
        .or(parse_literal("{")
            .and_keep(sep_by0_trailing(
                || {
                    parse_literal("_")
                        .map(|()| String::new())
                        .or(parse_identifier_raw
                            .map(str::to_string)
                            .and_drop(parse_literal(":"))
                            .and_drop(parse_literal("_")))
                },
                || parse_literal(","),
            ))
            .and_drop(parse_literal("}"))
            .map(HeadKey::TupleType))
        .parse(state)
}

/// The name a declaration of Curios/Core declares, which is absolute: a path, whose last segment is its label, or a witness's identity, which is its own, its label the identity's own text without the blanks a parse runs on over.
fn parse_declared_name<'a>(state: ParserState<'a>) -> Parsed<'a, (Global, Label)> {
    placed(parse_witness_name)
        .map(|(span, id)| {
            let label = Label::spanned(&span.source.text()[span.start..span.end], span.clone());

            (Global::Witness(id), label)
        })
        .or(parse_declaring_path)
        .parse(state)
}

/// `/a/b/c` where a declaration's name stands: the name it declares and the label `c`, committed once a `/` begins it, and a word no `/` begins refused where it stands.
fn parse_declaring_path<'a>(state: ParserState<'a>) -> Parsed<'a, (Global, Label)> {
    const ABSOLUTE: &[&str] = &[
        "in Curios/Core, a declaration is named by its absolute path",
        "write `def /std/Nat/add …`",
    ];
    look_ahead(take_exact("/"))
        .map_err(ABSOLUTE)
        .or(placed(parse_identifier_raw).flat_map(|(word, _)| fail_at(&word, ABSOLUTE)))
        .and_keep(commit(parse_name.flat_map(|name| {
            match (name.leaf_span(), name.absolute()) {
                (Some(span), Some(declared)) => {
                    match undeclarable(name.last(), DECLARATION_HAS_A_NAME) {
                        Some(refusal) => fail_at(span, refusal).boxed(),
                        None => {
                            let label = Label::spanned(name.last(), span.clone());

                            pure((Global::Authored(declared), label)).boxed()
                        }
                    }
                }
                _ => fail(ABSOLUTE).boxed(),
            }
        })))
        .parse(state)
}

/// One item of a file, past the decorator before it. Any other word may begin the entry a file closes with.
fn parse_core_item<'a>(state: ParserState<'a>) -> Parsed<'a, CoreItem> {
    CoreText::parse_fields
        .and(placed(parse_identifier_raw).and_drop(parse_whitespace))
        .flat_map(|(fields, (at, word))| match Keyword::read(word) {
            Some(Keyword::Test) => commit(parse_test_member(fields))
                .map(CoreItem::Test)
                .boxed(),
            // Named by a path alone: a host is asked for a declaration by the path it is at, which a witness has none of.
            Some(Keyword::Foreign) => commit(declaring_as(
                parse_declaring_path,
                fields,
                past_signature(parse_arrow),
            ))
            .map(|((core, label), signature)| {
                CoreItem::Foreign(CoreForeign {
                    core,
                    label,
                    signature,
                })
            })
            .boxed(),
            Some(Keyword::Def) => commit(
                parse_def_member(None, fields, false)
                    .and_drop(parse_terminator("a `def`"))
                    .and_drop(parse_whitespace),
            )
            .map(CoreItem::Def)
            .boxed(),
            Some(Keyword::Induct) => commit(parse_top_induct_body(None, fields, false))
                .map(CoreItem::Induct)
                .boxed(),
            Some(Keyword::Struct) => commit(parse_struct_member(None, fields, false))
                .map(CoreItem::Struct)
                .boxed(),
            Some(Keyword::Concept) => commit(parse_concept_member(None, fields, false))
                .map(CoreItem::Concept)
                .boxed(),
            _ => decline_at(&at, "expected: an item of Curios/Core").boxed(),
        })
        .parse(state)
}

/// The entry a program closes with and the type it states on the line beneath it, where the file closes with one.
fn parse_core_entry<'a>(state: ParserState<'a>) -> Parsed<'a, Option<CoreEntry>> {
    parse_term
        .and(
            parse_literal(":")
                .and_keep(parse_term)
                .map(Some)
                .or(pure(None)),
        )
        .map(|(body, type_)| Some(CoreEntry { body, type_ }))
        .or(pure(None))
        .parse(state)
}

/// What the formatter reads a `.crsc` as: its file, each item's span parallel to its items, and every comment the parse consumed, ascending.
pub struct CoreFormatInput {
    pub file: CoreFile,
    pub item_spans: Vec<Span>,
    pub comments: Vec<Span>,
}

/// `source` read whole as a file of Curios/Core, for the formatter: each item's span kept beside it, as a module's are ([`parse_for_format`](crate::parse_for_format)), and the comments the parse consumed.
pub fn parse_core_for_format(source: &Arc<Source>) -> Result<CoreFormatInput, ParserError> {
    let Ran { value, kept } = CoreFile::read(source)?;
    let (file, item_spans) = value;

    Ok(CoreFormatInput {
        file,
        item_spans,
        comments: kept,
    })
}

impl CoreFile {
    /// The file `source` holds, read whole.
    pub fn parse(source: &Arc<Source>) -> Result<Self, ParserError> {
        Self::parse_spanned(source).map(|(file, _)| file)
    }

    /// [`CoreFile::parse`], each item's span kept beside it in the order of the items: what the formatter lays a file out by, and a reader anchors the module it makes by.
    pub fn parse_spanned(source: &Arc<Source>) -> Result<(Self, Vec<Span>), ParserError> {
        Self::read(source).map(|ran| ran.value)
    }

    /// [`CoreFile::parse_spanned`], beside the comments its parse kept.
    fn read(source: &Arc<Source>) -> Result<Ran<(Self, Vec<Span>)>, ParserError> {
        let Ran { value, kept } = run_parser(source, |state| {
            parse_file_head
                .and_keep(many0(|| spanned(parse_core_item)))
                .and(parse_core_entry)
                .and_drop(take_eof())
                .parse(state)
        })?;
        let (items, entry) = value;
        let (spans, items) = items.into_iter().unzip();

        Ok(Ran {
            value: (CoreFile { items, entry }, spans),
            kept,
        })
    }
}

impl FromStr for CoreFile {
    type Err = ParserError;

    fn from_str(input: &str) -> Result<Self, Self::Err> {
        CoreFile::parse(&Source::inline(input))
    }
}
