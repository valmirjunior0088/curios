use {
    super::{
        FIELD_HAS_A_NAME, Grammar, TUPLE_FIELD_TAKES_NO_MARK, begins_a_name, digit_led, is_place,
        members, parse_apply_argument, parse_block_string_literal, parse_bool_intrinsic,
        parse_bytes_literal, parse_char_lit, parse_decorated_label, parse_func_pattern_param,
        parse_func_type_param, parse_held, parse_leave, parse_list_literal, parse_literal,
        parse_mark, parse_name, parse_number, parse_string_literal, parse_word_raw,
        parse_written_word, refuse_dangling_dot, slot_of, sugar,
    },
    crate::{
        Binder, Dialect, FuncParam, FuncTypeParam, Label, Slot, StructLit, StructLitEntry, Subterm,
        Term, Tuple, TupleField, TupleType, TupleTypeParam, parse_body, parse_identifier_raw,
        parse_term, parse_whitespace, reserved_keyword,
    },
    curios_common::{Plicity, is_reserved},
    curios_parse::{
        Parsed, Parser, ParserState, ahead, commit, fail, fail_at, fail_from, look_ahead, mark,
        not_ahead, placed, pure, raise, refusal, sep_by0_trailing, take_exact,
    },
    std::iter,
};

pub fn parse_intrinsic<'a, D: Grammar>(state: ParserState<'a>) -> Parsed<'a, Term<D>> {
    parse_bool_intrinsic
        // A numeral's dangling dot is refused ahead of both numeral forms, and a number reads its decimal form first: `5.0` is a `Flt`, not the integer `5` projected.
        .or(refuse_dangling_dot)
        // The packed literal is tried ahead of the numerals, whose decimal form would read the `0` of its `0x[` and leave the rest.
        .or(parse_bytes_literal)
        .or(parse_number)
        .or(parse_char_lit)
        // The block form is tried first, since its opener begins with the one-line form's.
        .or(parse_block_string_literal)
        .or(parse_string_literal)
        .or(parse_list_literal)
        .parse(state)
}

pub fn parse_parens<'a, D: Grammar>(state: ParserState<'a>) -> Parsed<'a, Term<D>> {
    parse_literal("(")
        .and_keep(parse_term::<D>)
        .and_drop(parse_literal(")"))
        .parse(state)
}

// A tuple type's field: [`parse_field_member`], and a mark refused where none of its forms read the field.
pub fn parse_tuple_type_field<'a, D: Grammar>(
    state: ParserState<'a>,
) -> Parsed<'a, TupleTypeParam<D>> {
    parse_field_member.or(refuse_field_mark).parse(state)
}

/// The leave a field's signature sugar is read under, its label under its decorator, and the parameters the sugar writes.
type SugaredField<D> = (<D as Dialect>::Leave, Binder<D>, Vec<FuncTypeParam<D>>);

// A Σ-type / struct-declaration field, past whatever mark its site takes: an optional label and the field type, or the signature sugar `label(params) -> type` — kept as written in the AST node (`func_params`); `into_core` undoes the sugar. Shared by tuple types and `struct` decls. The sugared catch spans through `->`, so a positional field that merely starts with an application (`f(x)`) backtracks cleanly.
pub fn parse_field_member<'a, D: Grammar>(state: ParserState<'a>) -> Parsed<'a, TupleTypeParam<D>> {
    refuse_underscore_field_label
        .or(parse_leave::<D>.and(
            parse_decorated_label::<D>.and(
                parse_literal("(")
                    .and_keep(sep_by0_trailing(parse_func_type_param, || {
                        parse_literal(",")
                    }))
                    .and_drop(parse_literal(")")),
            ),
        ))
        .and_drop(parse_literal("->"))
        // Past the arrow the list is this sugar's, so a member it refuses is its own to report.
        .flat_map(|(leave, (labelled, params))| {
            members(params).map(move |params| (leave, labelled, params))
        })
        // A field's type position commits once its introducer is read: past a `->` or a `:` nothing else may stand here, and the unlabeled alternative below would otherwise read the label alone as the whole type and leave the enclosing `}` to complain at the introducer.
        .and(commit(parse_term::<D>))
        .map(
            |((leave, binder, params), output): (SugaredField<D>, Term<D>)| TupleTypeParam {
                binder: Some(Slot::Binder(binder)),
                func_params: Some(D::sugar(leave, params)),
                type_: output,
            },
        )
        .or(parse_decorated_label::<D>
            .and_drop(parse_literal(":"))
            .and(commit(parse_term::<D>))
            .map(|(binder, type_): (Binder<D>, Term<D>)| TupleTypeParam {
                // What Curios/Core's decorator states of an unlabelled field's binder stands before a word, which `_` is there and nowhere else: `_` alone is refused above.
                binder: Some(slot_of(binder.core, binder.label)),
                func_params: None,
                type_,
            }))
        .or(refuse_numbered_field_label)
        .or(parse_term::<D>.map(|type_| TupleTypeParam {
            binder: None,
            func_params: None,
            type_,
        }))
        .or(refuse_keyword_field_label)
        .parse(state)
}

// A word that begins with a digit written where a field is labelled. Tried ahead of the positional field, which would read a number and leave the `:` to answer for a mistake about a name: no type is a number and then a colon, so the refusal is exact, and commits.
fn refuse_numbered_field_label<'a, D: Grammar>(
    state: ParserState<'a>,
) -> Parsed<'a, TupleTypeParam<D>> {
    mark()
        .and(parse_word_raw.and_then(|word| match begins_a_name(word) {
            true => Err("not a number written as a field label"),
            false => Ok(word),
        }))
        .flat_map(|(start, word)| refusal(&start, digit_led(word)))
        .and_drop(parse_whitespace)
        .and_drop(look_ahead(parse_literal(":")))
        .flat_map(|report| commit(raise(report)))
        .parse(state)
}

// `_` written where a field is labelled. A field has a name of its own, which a projection reads it by and a literal sets it by, and `_` holds a place and names nothing: tried ahead of the labelled forms, which would take it for a label, and committed, since no type is `_` and then a colon or a parameter list.
fn refuse_underscore_field_label<'a, T: 'a>(state: ParserState<'a>) -> Parsed<'a, T> {
    mark()
        .and(parse_identifier_raw)
        .and_drop(parse_whitespace)
        .and_drop(look_ahead(parse_literal(":").or(parse_literal("("))))
        .flat_map(|(start, word)| match word == "_" {
            true => commit(fail_from(&start, FIELD_HAS_A_NAME)).boxed(),
            false => fail("not `_` written as a field label").boxed(),
        })
        .parse(state)
}

// A mark written where a tuple type's field is declared. Tried last, as the keyword refusal is and for its reason: no field form begins with `@` or with `use`, so reaching this means none read the field, and neither can begin a term, so the refusal commits.
fn refuse_field_mark<'a, D: Grammar>(state: ParserState<'a>) -> Parsed<'a, TupleTypeParam<D>> {
    mark()
        .and(parse_mark)
        .flat_map(|(start, plicity)| match plicity {
            Plicity::Explicit => fail("not a mark written on a field").boxed(),
            Plicity::Implicit | Plicity::Witness => {
                commit(fail_from(&start, TUPLE_FIELD_TAKES_NO_MARK)).boxed()
            }
        })
        .parse(state)
}

// A keyword written where a field is labelled. Tried last, so reaching it means none of the three real forms could read this field, and it commits: `parse_label` refuses a keyword uncommittedly — it has to, since a positional field is a term and a term may open with one — and the refusal would then be discarded for the enclosing `}`, which is reported as expected where a field is written `end : Nat`.
//
// The introducer is required, and is what keeps this from claiming a positional field that merely opens with a keyword: `{ match b | true => T end }` reaches here only if the term failed, and its `match` is followed by a scrutinee rather than by `:` or `(`, so the arm's own diagnosis stands. A term that *is* `<keyword> (` — a `let` over a tuple pattern — parses as the positional form and never reaches this alternative at all.
fn refuse_keyword_field_label<'a, D: Grammar>(
    state: ParserState<'a>,
) -> Parsed<'a, TupleTypeParam<D>> {
    placed(parse_identifier_raw)
        .and_drop(parse_whitespace)
        .and_drop(look_ahead(parse_literal(":").or(parse_literal("("))))
        .flat_map(|(span, word)| match is_reserved(word) {
            true => commit(fail_at(&span, reserved_keyword(word))).boxed(),
            false => fail("not a keyword written as a field label").boxed(),
        })
        .parse(state)
}

pub fn parse_tuple_type<'a, D: Grammar>(state: ParserState<'a>) -> Parsed<'a, Term<D>> {
    parse_literal("{")
        .and_keep(sep_by0_trailing(parse_tuple_type_field, || {
            parse_literal(",")
        }))
        .and_drop(parse_literal("}"))
        .map(|fields| {
            Subterm::TupleType(TupleType {
                fields: fields.into_iter().collect(),
            })
        })
        .map(Into::into)
        .parse(state)
}

// A parsed labeled-field prefix: the label and, for the definition sugar, the written lambda-parameter list.
type TupleFieldPrefix<D> = (Label, Option<Vec<FuncParam<D>>>);

// The committing prefix of a labeled tuple/struct-literal field: `label =` or the definition sugar `label(params) =>`. It fails recoverably but for the old form of the sugar ([`parse_field_arrow`]), so a positional field that merely starts with an identifier or an application backtracks cleanly; the `=` is guarded against `==` and `=>` via `not_ahead`, mirroring the bind arm's idiom, since `(a == b, 2)` is a positional field whose value begins with a name and must not be read as the label `a`. The sugar's list is a call's as far as its closing parenthesis — `f(@A, use dict, x)` is both — so a member the sugar refuses is held until the `=` and raised past it.
pub fn parse_tuple_field_prefix<'a, D: Grammar>(
    state: ParserState<'a>,
) -> Parsed<'a, TupleFieldPrefix<D>> {
    parse_written_word
        .and(
            parse_literal("(")
                .and_keep(sep_by0_trailing(parse_func_pattern_param, || {
                    parse_literal(",")
                }))
                .and_drop(parse_literal(")"))
                .and_drop(parse_field_arrow)
                .map(Some)
                .or(parse_field_equals.map(|()| None)),
        )
        .flat_map(|(label, func_params): (Label, _)| match func_params {
            Some(params) => members(params)
                .map(move |params| (label, Some(params)))
                .boxed(),
            None => pure((label, None)).boxed(),
        })
        .parse(state)
}

// The `=>` a field over parameters takes. A lone `=` in its place is the old form, `label(params) = value`, which no positional field reads as, a term holding no `=` at its top: the field then commits, so the arrow is what the report expects there, where the positional reading would leave the list's close to complain at a parameter.
fn parse_field_arrow<'a>(state: ParserState<'a>) -> Parsed<'a, ()> {
    look_ahead(parse_field_equals)
        .map(|()| true)
        .or(pure(false))
        .flat_map(|old| match old {
            true => commit(parse_literal("=>")).boxed(),
            false => parse_literal("=>").boxed(),
        })
        .parse(state)
}

// The `=` a labeled field's prefix ends in, guarded against `==` and `=>`.
pub fn parse_field_equals<'a>(state: ParserState<'a>) -> Parsed<'a, ()> {
    not_ahead("==")
        .and_drop(not_ahead("=>"))
        .and_drop(take_exact("="))
        .and_drop(parse_whitespace)
        .parse(state)
}

// A labeled field's value: a body where the field is written as a function, `label(params) => body`, and a term where it is a value.
fn field_value<'a, D: Grammar>(function: bool) -> impl Parser<'a, Term<D>> {
    match function {
        true => parse_body::<D>.boxed(),
        false => parse_term::<D>.boxed(),
    }
}

// A tuple-literal / struct-literal field: `label = value`, the definition sugar `label(params) => value` — kept as written in the AST node (`func_params`); `into_core` undoes the sugar — or a positional value. A label is a program's sugar, Core holding each field in its place.
pub fn parse_tuple_field<'a, D: Grammar>(state: ParserState<'a>) -> Parsed<'a, TupleField<D>> {
    parse_leave::<D>
        .and(parse_tuple_field_prefix)
        // Past a guarded `=` the value must follow: no positional field can hold one at its top level, so the field owns the diagnosis rather than falling back to the positional reading and leaving the enclosing `}` or `)` to complain at the label.
        .flat_map(|(leave, prefix)| {
            commit(field_value(prefix.1.is_some())).map(move |value| (leave, prefix, value))
        })
        .map(|(leave, (label, func_params), value)| TupleField {
            label: Some(D::sugar(leave, label)),
            func_params: func_params.map(|params| D::sugar(leave, params)),
            value,
        })
        .or(parse_term::<D>.map(|value| TupleField {
            label: None,
            func_params: None,
            value,
        }))
        .parse(state)
}

// The comma after a tuple literal's first field, which is what tells a tuple from a term in parentheses, `(x,)` from `(x)`. A labeled field has told the two apart already, no term in parentheses holding a field's `=` or `=>` at its top, so its comma is committed to and `(a = 1)` is refused at its `)`; an unlabeled field without one leaves the text to the parenthesized reading.
fn parse_first_comma<'a>(labeled: bool) -> impl Parser<'a, ()> {
    match labeled {
        true => commit(parse_literal(",")).boxed(),
        false => parse_literal(",").boxed(),
    }
}

pub fn parse_tuple<'a, D: Grammar>(state: ParserState<'a>) -> Parsed<'a, Term<D>> {
    parse_literal("(")
        .and_keep(parse_tuple_field)
        .flat_map(|first| parse_first_comma(first.label.is_some()).map(move |()| first))
        .and(sep_by0_trailing(parse_tuple_field, || parse_literal(",")))
        .map(|(first, rest)| iter::once(first).chain(rest).collect::<Vec<_>>())
        .and_drop(parse_literal(")"))
        .map(|fields| Subterm::Tuple(Tuple { fields }))
        .map(Into::into)
        .parse(state)
}

// A struct-literal entry: a `use <term>` fill for a concept's `use`-marked field (the call-site argument form — a mark can never begin a field label or value), or a field, plain or under `@`: after the mark comes the field as a plain one is written, `label = value`, or a name or a value alone; `@_` parses, and elaboration refuses it as a field with no name.
pub fn parse_struct_entry<'a, D: Grammar>(state: ParserState<'a>) -> Parsed<'a, StructLitEntry<D>> {
    parse_mark
        .flat_map(|plicity| match plicity {
            Plicity::Witness => sugar::<D, _>(parse_held.or(parse_term::<D>))
                .map(StructLitEntry::Use)
                .boxed(),
            Plicity::Implicit => sugar::<D, _>(
                parse_held
                    .map(|value| TupleField {
                        label: None,
                        func_params: None,
                        value,
                    })
                    .or(parse_tuple_field),
            )
            .map(StructLitEntry::Implicit)
            .boxed(),
            Plicity::Explicit => parse_tuple_field.map(StructLitEntry::Field).boxed(),
        })
        .parse(state)
}

// A struct literal's entries, a comma apart, with one trailing comma.
fn parse_struct_entries<'a, D: Grammar>(
    state: ParserState<'a>,
) -> Parsed<'a, Vec<StructLitEntry<D>>> {
    sep_by0_trailing(parse_struct_entry, || parse_literal(",")).parse(state)
}

// A struct literal: `Name { … }` or `Name(args) { … }`, where a list with nothing written, `Name() { … }`, is kept as the application it is and not read as the bare name. The trailing `{` is the commit point — it distinguishes the literal from a bare name / name-application (no brace) and from a Σ-type `{ x : A }` (no head name), so there is no grammar conflict. Plain entries reuse the tuple-value grammar (`label = value`, or a name or a value alone) and `use <term>` fills a concept's `use`-marked field; the head's arguments are a call's, marks included, since an applied head is an application of the type former.
pub fn parse_struct_lit<'a, D: Grammar>(state: ParserState<'a>) -> Parsed<'a, Term<D>> {
    parse_name
        .and(
            parse_literal("(")
                .and_keep(sep_by0_trailing(parse_apply_argument, || {
                    parse_literal(",")
                }))
                .and_drop(parse_literal(")"))
                .map(Some)
                .or(pure(None)),
        )
        // `_` heads a literal only where its `{` follows. Anywhere else it is no term, declined where it stands rather than told that it wants a `{`.
        .and(ahead())
        .and_then(
            |(head, rest)| match is_place(&head.0) && !rest.starts_with('{') {
                true => Err("`_` is no term"),
                false => Ok(head),
            },
        )
        .and_drop(parse_literal("{"))
        // A `..base` spread is written first, before the entries and a comma apart from them: no term begins with `..` — a leading-dot float has a single dot — so a `..` anywhere else begins no entry.
        .and(commit(
            sugar::<D, _>(parse_literal("..").and_keep(parse_term::<D>))
                .map(Some)
                .and(
                    parse_literal(",")
                        .and_keep(parse_struct_entries)
                        .or(pure(Vec::new())),
                )
                .or(parse_struct_entries.map(|entries| (None, entries)))
                .and_drop(parse_literal("}")),
        ))
        .map(|((head, params), (spread, entries))| {
            Subterm::StructLit(StructLit {
                head,
                params,
                spread,
                entries,
            })
            .into()
        })
        .parse(state)
}
