//! A nominal family, a constructor's value, a record type, and a record literal.
//!
//! **A call of a former's definition builds that call**, so a family applied as a node of its own is the same call under `#{node = InductType}`, its parameters and then its indices each a call, marked as its declaration marks them; a record type is `#{node = StructType}` over its former's call. **A constructor's value is the call of its constructor's definition**, named under its family, under `#{node = Variant}`, its family's parameters under `@` ahead of its payload. **A record literal is the former's call and its fields between braces**, every field in declaration order, its parameters written where it has any; one as it was written states the entries it was written with, its spread's first, `#{entries = [Spread, Field(Some(a)), Use]}`. A certified string is the literal it stands for where the spelling names the declaration that certifies one.

use {
    super::{
        Decoration, Fields, ReadError, Reader, Refusal, bracketed, call, called, core_read,
        malformed, term_global, term_word, tree, universe_suffix, universes_read,
        universes_written, value, value_list, value_variant, verbatim, word, word_value,
    },
    crate::{
        CoreText, Frame, Rendered, StructLit, StructLitEntry, TupleField, argument, name_of,
        nominal_arguments, string_literal, sub,
    },
    curios_common::Plicity,
    curios_core::{
        Atom, FieldLabel, Global, InductType, Struct, StructEntry, StructType, Term, Transient,
        Universes, Variant, WrittenStruct,
    },
};

/// The fields a nominal node's decorator sets: the node it is, and the instance it stands at where it states one.
fn nominal_fields<D: Rendered>(
    node: &'static str,
    universes: &Universes,
    frame: Frame<'_, D>,
) -> Vec<Decoration<D>> {
    let mut fields = Vec::<Decoration<D>>::from([("node", word_value(node))]);
    if let Some(universes) = universes_written(universes, frame) {
        fields.push(("universes", universes));
    }

    fields
}

/// A nominal declaration's name as it is written: in a reader's spelling, with the instance it stands at after it, a token no grammar reads.
fn nominal_name<D: Rendered>(
    name: &Global,
    universes: &Universes,
    frame: Frame<'_, D>,
) -> crate::Term<D> {
    match frame.reader() {
        None => frame.global(name),
        Some(leave) => match universe_suffix(universes, frame) {
            suffix if suffix.is_empty() => frame.global(name),
            suffix => verbatim(leave, format!("{}{suffix}", frame.spelling.symbol(name))),
        },
    }
}

/// A family as the call of its former: its parameters, then its indices where it has any; in a reader's spelling, each list only where it holds any, and the bare name where it has neither.
pub fn family_written<D: Rendered>(
    InductType {
        name,
        universes,
        params,
        indices,
    }: InductType,
    frame: Frame<'_, D>,
) -> crate::Term<D> {
    let marks = frame
        .spelling
        .nominal_marks(&name, params.len() + indices.len());
    let offset = params.len();
    let mut written = nominal_name(&name, &universes, frame);
    // Curios/Core writes the parameters' list even where it is empty, so the indices are the second list wherever there are any.
    if !params.is_empty() || frame.core_text() {
        written = call(written, nominal_arguments(params, marks, 0, frame));
    }
    if !indices.is_empty() {
        written = call(written, nominal_arguments(indices, marks, offset, frame));
    }

    frame.decorated(nominal_fields("InductType", &universes, frame), written)
}

/// A constructor's value as the call of its constructor's definition: its family's parameters under `@`, then its payload.
pub fn variant_written<D: Rendered>(
    Variant {
        name,
        universes,
        params,
        tag,
        payload,
    }: Variant,
    frame: Frame<'_, D>,
) -> crate::Term<D> {
    // A reader writes a constructor's value as the constructor's call, its family's parameters left for inference.
    if let Some(leave) = frame.reader() {
        let constructor = match universe_suffix(&universes, frame) {
            suffix if suffix.is_empty() => constructor_name(&name, &tag, frame),
            suffix => verbatim(
                leave,
                format!(
                    "{}{suffix}/{}",
                    frame.spelling.symbol(&name),
                    tag.as_string()
                ),
            ),
        };
        return match payload.is_empty() {
            true => constructor,
            false => called(
                constructor,
                payload.into_iter().map(|field| sub(field, frame)).collect(),
            ),
        };
    }
    let arguments = params
        .into_iter()
        .map(|param| argument(Plicity::Implicit, sub(param, frame)))
        .chain(
            payload
                .into_iter()
                .map(|field| argument(Plicity::Explicit, sub(field, frame))),
        )
        .collect::<Vec<crate::Argument<D>>>();

    frame.decorated(
        nominal_fields("Variant", &universes, frame),
        call(constructor_name(&name, &tag, frame), arguments),
    )
}

/// A constructor's definition named under its family: the family's path and the tag, as the spelling spells that path.
fn constructor_name<D: Rendered>(name: &Global, tag: &Atom, frame: Frame<'_, D>) -> crate::Term<D> {
    match name {
        Global::Authored(family) => {
            frame.global(&Global::Authored(family.with(tag.as_string().as_str())))
        }
        Global::Witness(_) => word(format!(
            "{}/{}",
            frame.spelling.symbol(name),
            tag.as_string()
        )),
    }
}

/// A record type as the call of its former.
pub fn record_written<D: Rendered>(
    StructType {
        name,
        universes,
        params,
    }: StructType,
    frame: Frame<'_, D>,
) -> crate::Term<D> {
    let marks = frame.spelling.nominal_marks(&name, params.len());
    if !frame.core_text() && params.is_empty() {
        return nominal_name(&name, &universes, frame);
    }
    let written = call(
        nominal_name(&name, &universes, frame),
        nominal_arguments(params, marks, 0, frame),
    );

    frame.decorated(nominal_fields("StructType", &universes, frame), written)
}

/// A record literal: its former's call where it states parameters, and its fields between braces.
pub fn literal_written<D: Rendered>(
    Struct {
        name,
        universes,
        params,
        fields,
    }: Struct,
    frame: Frame<'_, D>,
) -> crate::Term<D> {
    if let Some(literal) = string_literal(&name, &fields, frame.spelling) {
        return literal;
    }

    literal_spelled(&name, &universes, params, fields, None, frame)
}

/// A record literal as it was written: its spread's base and then each entry's value between braces, under the entries it was written with, as Core names them, the spread first.
pub fn written_literal_written<D: Rendered>(
    WrittenStruct {
        name,
        params,
        spread,
        entries,
    }: WrittenStruct,
    frame: Frame<'_, D>,
) -> crate::Term<D> {
    let (marks, fields) = spread
        .map(|base| (word("Spread"), base))
        .into_iter()
        .chain(
            entries
                .into_iter()
                .map(|(entry, value)| (entry_written(&entry), value)),
        )
        .unzip();

    literal_spelled(
        &name,
        &Universes::default(),
        params,
        fields,
        Some(marks),
        frame,
    )
}

/// A record literal over `fields`, under `entries` where it states the ones it was written with.
fn literal_spelled<D: Rendered>(
    name: &Global,
    universes: &Universes,
    params: Vec<Term>,
    fields: Vec<Term>,
    entries: Option<Vec<crate::Term<D>>>,
    frame: Frame<'_, D>,
) -> crate::Term<D> {
    let marks = frame.spelling.nominal_marks(name, params.len());
    // A reader writes a literal by its record's name, its parameters left for inference.
    let stated = !params.is_empty() && frame.core_text();
    let head = match stated {
        true => frame.global(name),
        false => nominal_name(name, universes, frame),
    };
    let head = match head.as_subterm() {
        crate::Subterm::Name(head) => head.clone(),
        // A head the shown spelling writes as a token is a literal's head no grammar reads, written as that token.
        _ => name_of(&format!(
            "{}{}",
            frame.spelling.symbol(name),
            match frame.core_text() {
                true => String::new(),
                false => universe_suffix(universes, frame),
            }
        )),
    };
    let literal = tree(crate::Subterm::StructLit(StructLit {
        head,
        params: stated.then(|| nominal_arguments(params, marks, 0, frame)),
        spread: None,
        entries: fields
            .into_iter()
            .map(|field: Term| {
                StructLitEntry::Field(TupleField {
                    label: None,
                    func_params: None,
                    value: sub(field, frame),
                })
            })
            .collect(),
    }));
    let mut decoration = Vec::<Decoration<D>>::new();
    if let Some(universes) = universes_written(universes, frame) {
        decoration.push(("universes", universes));
    }
    if let Some(entries) = entries {
        decoration.push((
            "entries",
            bracketed(entries.into_iter().map(value).collect()),
        ));
    }

    frame.decorated(decoration, literal)
}

/// How a written literal wrote one of its entries, as Core names it.
fn entry_written<D: Rendered>(entry: &StructEntry) -> crate::Term<D> {
    let label = |label: &Option<FieldLabel>| match label {
        Some(label) => called(word("Some"), vec![word(label.as_str())]),
        None => word("None"),
    };
    match entry {
        StructEntry::Field(written) => called(word("Field"), vec![label(written)]),
        StructEntry::Implicit(written) => called(word("Implicit"), vec![label(written)]),
        StructEntry::Use => word("Use"),
    }
}

/// The instance a nominal node stands at: none, or what `universes` states.
fn nominal_universes(fields: &mut Fields<'_>) -> Result<Universes, ReadError> {
    match fields.take("universes") {
        Some(value) => universes_read(value),
        None => Ok(Universes::default()),
    }
}

/// A call's head and its arguments' terms, each read under whatever mark it is written with: a nominal node's arguments are marked as its declaration marks them where the spelling knows it, and the mark is no part of the node.
fn call_parts<'t>(
    term: &'t crate::Term<CoreText>,
    what: &'static str,
) -> Result<(&'t crate::Term<CoreText>, Vec<&'t crate::Term<CoreText>>), ReadError> {
    match term.as_subterm() {
        crate::Subterm::Apply(crate::Apply { head, arguments }) => Ok((
            head,
            arguments.iter().map(|argument| &argument.term).collect(),
        )),
        _ => Err(ReadError::at(Refusal::Malformed(what), term.span())),
    }
}

/// Each of `terms` read.
fn terms_read(
    terms: &[&crate::Term<CoreText>],
    reader: &mut Reader<'_>,
) -> Result<Vec<Term>, ReadError> {
    terms.iter().map(|term| core_read(term, reader)).collect()
}

/// A family as a node of its own, `#{node = InductType} /F(params)(indices)`: its former's call over its parameters, then over its indices where it has any.
pub fn family_read(
    operand: &crate::Term<CoreText>,
    fields: &mut Fields<'_>,
    reader: &mut Reader<'_>,
) -> Result<Term, ReadError> {
    const CALL: &str = "a family's call, `/F(params)` and its indices' after it";
    let (head, outer) = call_parts(operand, CALL)?;
    let (name, params, indices) = match term_global(head) {
        Some(name) => (name, outer, Vec::new()),
        None => {
            let (former, params) = call_parts(head, CALL)?;
            let name = term_global(former)
                .ok_or_else(|| ReadError::at(Refusal::Malformed(CALL), former.span()))?;
            (name, params, outer)
        }
    };
    let universes = nominal_universes(fields)?;

    Ok(Term::from(curios_core::Subterm::InductType(InductType {
        name,
        universes,
        params: terms_read(&params, reader)?,
        indices: terms_read(&indices, reader)?,
    })))
}

/// A constructor's value, `#{node = Variant} /F/tag(@params, payload)`: its family's parameters under `@`, then its payload.
pub fn variant_read(
    operand: &crate::Term<CoreText>,
    fields: &mut Fields<'_>,
    reader: &mut Reader<'_>,
) -> Result<Term, ReadError> {
    const CALL: &str = "a constructor's call, `/F/tag(@params, payload)`";
    let refused = || ReadError::at(Refusal::Malformed(CALL), operand.span());
    let crate::Subterm::Apply(crate::Apply { head, arguments }) = operand.as_subterm() else {
        return Err(refused());
    };
    let Some(Global::Authored(constructor)) = term_global(head) else {
        return Err(refused());
    };
    if constructor.is_root() {
        return Err(refused());
    }
    let hidden = arguments
        .iter()
        .take_while(|argument| argument.plicity == Plicity::Implicit)
        .count();
    if arguments[hidden..]
        .iter()
        .any(|argument| argument.plicity != Plicity::Explicit)
    {
        return Err(refused());
    }
    let (params, payload) = arguments.split_at(hidden);
    let universes = nominal_universes(fields)?;

    Ok(Term::from(curios_core::Subterm::Variant(Variant {
        name: Global::Authored(constructor.without_last()),
        universes,
        params: params
            .iter()
            .map(|argument| core_read(&argument.term, reader))
            .collect::<Result<_, _>>()?,
        tag: Atom::from(constructor.last()),
        payload: payload
            .iter()
            .map(|argument| core_read(&argument.term, reader))
            .collect::<Result<_, _>>()?,
    })))
}

/// A record type as a node of its own, `#{node = StructType} /R(params)`: its former's call.
pub fn record_read(
    operand: &crate::Term<CoreText>,
    fields: &mut Fields<'_>,
    reader: &mut Reader<'_>,
) -> Result<Term, ReadError> {
    const CALL: &str = "a record's call, `/R(params)`";
    let (head, params) = call_parts(operand, CALL)?;
    let name =
        term_global(head).ok_or_else(|| ReadError::at(Refusal::Malformed(CALL), head.span()))?;
    let universes = nominal_universes(fields)?;

    Ok(Term::from(curios_core::Subterm::StructType(StructType {
        name,
        universes,
        params: terms_read(&params, reader)?,
    })))
}

/// A record literal: its former's call where it states parameters, and every field between braces in declaration order, unlabelled; where it states the entries it was written with, the written literal, its spread's base first, which states no levels.
pub fn literal_read(
    crate::StructLit {
        head,
        params,
        spread,
        entries,
    }: &crate::StructLit<CoreText>,
    fields: &mut Fields<'_>,
    reader: &mut Reader<'_>,
) -> Result<Term, ReadError> {
    let refused = |what: &'static str| ReadError::at(Refusal::Malformed(what), head.span());
    if !head.is_abs() {
        return Err(refused("a literal's absolute name"));
    }
    if spread.is_some() {
        return Err(refused("a literal's field, unlabelled and in its place"));
    }
    let name = Global::Authored(*head.qualifier());
    let params = match params {
        Some(arguments) => arguments
            .iter()
            .map(|argument| core_read(&argument.term, reader))
            .collect::<Result<_, _>>()?,
        None => Vec::new(),
    };
    let values: Vec<Term> = entries
        .iter()
        .map(|entry| match entry {
            StructLitEntry::Field(TupleField {
                label: None,
                func_params: None,
                value,
            }) => core_read(value, reader),
            _ => Err(refused("a literal's field, unlabelled and in its place")),
        })
        .collect::<Result<_, _>>()?;
    let Some(written) = fields.take("entries") else {
        let universes = nominal_universes(fields)?;

        return Ok(Term::from(curios_core::Subterm::Struct(Struct {
            name,
            universes,
            params,
            fields: values,
        })));
    };
    let marks = value_list(written)?
        .iter()
        .map(entry_read)
        .collect::<Result<Vec<_>, _>>()?;
    if marks.len() != values.len() {
        return Err(refused("a literal's entries, one for each field it writes"));
    }
    let mut written = marks.into_iter().zip(values).peekable();
    // A spread stands first and once, as the program's grammar takes it.
    let spread = written
        .next_if(|(mark, _)| matches!(mark, EntryRead::Spread))
        .map(|(_, base)| base);
    let entries = written
        .map(|(mark, value)| match mark {
            EntryRead::Entry(entry) => Ok((entry, value)),
            EntryRead::Spread => Err(refused(
                "a literal's spread, its first entry and its only one",
            )),
        })
        .collect::<Result<_, _>>()?;

    Ok(Term::from(curios_core::Subterm::Transient(
        Transient::Struct(WrittenStruct {
            name,
            params,
            spread,
            entries,
        }),
    )))
}

/// One entry a written literal states: its spread, or an entry as Core names it.
enum EntryRead {
    Spread,
    Entry(StructEntry),
}

/// How a written literal wrote one of its entries, as Core names it.
fn entry_read(value: &crate::CoreValue) -> Result<EntryRead, ReadError> {
    let label = |held: &[&crate::Term<CoreText>]| match held {
        [written] if term_word(written) == Some("None") => Ok(None),
        [written] => match written.as_subterm() {
            crate::Subterm::Apply(crate::Apply { head, arguments })
                if term_word(head) == Some("Some") =>
            {
                match arguments.as_slice() {
                    [label] => term_word(&label.term)
                        .map(|label| Some(label.to_string()))
                        .ok_or_else(|| malformed("an entry's label", value)),
                    _ => Err(malformed("an entry's label", value)),
                }
            }
            _ => Err(malformed("`None` or `Some(label)`", value)),
        },
        _ => Err(malformed("an entry's label", value)),
    };
    let entry = match value_variant(value)? {
        ("Field", held) => StructEntry::Field(label(&held)?.map(FieldLabel::from)),
        ("Implicit", held) => StructEntry::Implicit(label(&held)?.map(FieldLabel::from)),
        ("Use", held) if held.is_empty() => StructEntry::Use,
        ("Spread", held) if held.is_empty() => return Ok(EntryRead::Spread),
        _ => return Err(malformed("a literal's entry, as Core names it", value)),
    };

    Ok(EntryRead::Entry(entry))
}
