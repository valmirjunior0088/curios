//! A tuple type, a tuple, and a projection.
//!
//! **A tuple type is `{a: A, B}`** and **a tuple `(a = x, y)`**, `()` the empty one. **`(h).0` builds a tuple's projection and `(h).label` one by a label no declaration resolved**, and a projection out of a declared record states the record and the field's place, `#{field = Struct(/Pair/Pair, 0)} (h).0`, as one by place no declaration resolved states `Position`.

use {
    super::{
        Fields, LabelRead, ReadError, Reader, Refusal, called, core_read, malformed, numeral,
        proving_telescope, telescope_read, term_global, term_number, tree, value, value_variant,
        word,
    },
    crate::{CoreText, Frame, Rendered, TupleField, TupleTypeParam, sub},
    curios_common::Plicity,
    curios_core::{
        Build, Field, Proj, Subterm, Telescope, Term, Tuple, TupleType, WrittenField, WrittenProj,
        WrittenTuple,
    },
    std::iter,
};

/// A tuple type: each field's type, under its label where it has one a reader wrote or a later field reads.
pub fn tuple_type_written<D: Rendered>(
    TupleType { telescope }: TupleType,
    frame: Frame<'_, D>,
) -> crate::Term<D> {
    let mut fields = Vec::with_capacity(telescope.len());
    let mut labels = Vec::with_capacity(telescope.len());
    let mut cursor = telescope.cursor();
    while let Some(curios_core::Entry { domain: type_, .. }) = cursor.entry() {
        let raw = cursor.label();
        let label = frame.label(raw);
        let core = frame.label_fields(raw);
        labels.push((label, type_.clone()));
        let named = match raw {
            Some(name) => name.hint().is_some() || cursor.binder_used(),
            None => false,
        };
        let type_ = sub(type_, frame);
        // What a decorator states of a field's binder stands before a label, so an unlabelled one that states something is written as `_`, which reads back as no hint.
        let word = match named {
            true => Some(frame.spelling.label(&label)),
            false => (!core.is_empty()).then(|| "_".to_string()),
        };
        fields.push(TupleTypeParam {
            core,
            label: word.map(crate::Label::from),
            func_params: None,
            type_,
        });
        cursor.advance(Term::free_var(&label));
    }
    frame.mint.note_tuple_labels(&labels);

    tree(crate::Subterm::TupleType(crate::TupleType { fields }))
}

/// A tuple: each field's value; the printer writes a lone one before a comma, which no parenthesized term ends with.
pub fn tuple_written<D: Rendered>(Tuple { fields }: Tuple, frame: Frame<'_, D>) -> crate::Term<D> {
    labelled_tuple(fields, iter::repeat(None), frame)
}

/// A tuple as it was written: each field's value, under its label where it was written with one.
pub fn written_tuple_written<D: Rendered>(
    WrittenTuple { fields, names }: WrittenTuple,
    frame: Frame<'_, D>,
) -> crate::Term<D> {
    labelled_tuple(fields, names, frame)
}

/// A tuple over `fields`, each under the label `names` gives it in turn where it gives one.
fn labelled_tuple<D: Rendered>(
    fields: Vec<Term>,
    names: impl IntoIterator<Item = Option<String>>,
    frame: Frame<'_, D>,
) -> crate::Term<D> {
    let fields = fields
        .into_iter()
        .zip(names)
        .map(|(field, name)| TupleField {
            label: name.map(crate::Label::from),
            func_params: None,
            value: sub(field, frame),
        })
        .collect();

    tree(crate::Subterm::Tuple(crate::Tuple { fields }))
}

/// A projection as it was written: by a label, or by a place no declaration resolved, which `field` states.
pub fn written_projection_written<D: Rendered>(
    WrittenProj { head, field }: WrittenProj,
    frame: Frame<'_, D>,
) -> crate::Term<D> {
    let head = sub(head, frame);
    match field {
        WrittenField::Label(label) => tree(crate::Subterm::Proj(crate::Proj {
            head,
            field: crate::Field::Label(label.as_str().into()),
        })),
        WrittenField::Position(index) => frame.decorated(
            vec![(
                "field",
                value(called(word("Position"), vec![numeral(index)])),
            )],
            tree(crate::Subterm::Proj(crate::Proj {
                head,
                field: crate::Field::Index(index),
            })),
        ),
    }
}

/// A projection: its head, then the slot it reads, under the record it reads where it is a structure's.
pub fn projection_written<D: Rendered>(
    Proj { head, field }: Proj,
    frame: Frame<'_, D>,
) -> crate::Term<D> {
    let read = |field: crate::Field| {
        tree(crate::Subterm::Proj(crate::Proj {
            head: sub(head, frame),
            field,
        }))
    };
    match field {
        Field::Tuple(index) => read(crate::Field::Index(index)),
        Field::Struct(record, index) => frame.decorated(
            vec![(
                "field",
                value(called(
                    word("Struct"),
                    vec![frame.global(&record), numeral(index)],
                )),
            )],
            read(crate::Field::Index(index)),
        ),
    }
}

/// A tuple type: each field's type under the fields before it, under its label where it has one, which is the field's own and no binder's hint alone.
pub fn tuple_type_read(
    crate::TupleType { fields }: &crate::TupleType<CoreText>,
    reader: &mut Reader<'_>,
) -> Result<Term, ReadError> {
    let entries = fields
        .iter()
        .map(|field| match &field.func_params {
            Some(_) => Err(ReadError::at(
                Refusal::ProgramForm("a field's signature sugar"),
                field.type_.span(),
            )),
            None => {
                let word = field.label.as_ref().map_or("_", |label| label.as_str());
                let label = LabelRead::of(&field.core, word, field.type_.span())?;
                Ok((Plicity::Explicit, label, &field.type_))
            }
        })
        .collect::<Result<Vec<_>, _>>()?;
    let (read, ()) = telescope_read(&entries, reader, &mut |_, _| Ok(()))?;
    let telescope = Telescope::build(
        read.into_iter().map(|(_, binder, type_)| (binder, type_)),
        (),
    );

    Ok(Term::from(Subterm::TupleType(TupleType {
        telescope: proving_telescope(telescope, &entries),
    })))
}

/// A tuple: each field's value, under the label it was written with where it carries one; a tuple with none is the tuple, and one with a label the tuple as it was written.
pub fn tuple_read(
    crate::Tuple { fields }: &crate::Tuple<CoreText>,
    reader: &mut Reader<'_>,
) -> Result<Term, ReadError> {
    let mut read = Vec::with_capacity(fields.len());
    for field in fields {
        if field.func_params.is_some() {
            return Err(ReadError::at(
                Refusal::ProgramForm("a field's definition sugar"),
                field.value.span(),
            ));
        }
        read.push((
            field.label.as_ref().map(|label| label.to_string()),
            core_read(&field.value, reader)?,
        ));
    }

    Ok(Term::tuple_named(read))
}

/// A projection: a tuple's slot, `(h).0`, or a label no declaration resolved, `(h).label`; a structure's slot and a position no declaration resolved are stated by `field`.
pub fn projection_read(
    crate::Proj { head, field }: &crate::Proj<CoreText>,
    fields: &mut Fields<'_>,
    reader: &mut Reader<'_>,
) -> Result<Term, ReadError> {
    let head = core_read(head, reader)?;
    let field = match (fields.take("field"), field) {
        (None, crate::Field::Index(index)) => Field::Tuple(*index),
        (None, crate::Field::Label(label)) => return Ok(Term::proj_label(head, label.as_str())),
        (Some(value), crate::Field::Index(index)) => {
            let slot = |held: &crate::Term<CoreText>| {
                term_number(held)
                    .and_then(|slot| usize::try_from(slot).ok())
                    .filter(|slot| slot == index)
                    .ok_or_else(|| malformed("the slot the projection reads", value))
            };
            match value_variant(value)? {
                ("Position", held) => match held.as_slice() {
                    [position] => return Ok(Term::proj_position(head, slot(position)?)),
                    _ => return Err(malformed("`Position(n)`", value)),
                },
                ("Struct", held) => match held.as_slice() {
                    [record, place] => Field::Struct(
                        term_global(record)
                            .ok_or_else(|| malformed("a structure's name", value))?,
                        slot(place)?,
                    ),
                    _ => return Err(malformed("`Struct(/R, n)`", value)),
                },
                _ => return Err(malformed("`Position(n)` or `Struct(/R, n)`", value)),
            }
        }
        (Some(value), crate::Field::Label(_)) => {
            return Err(malformed("a projection by place under `field`", value));
        }
    };

    Ok(Term::from(curios_core::Subterm::Proj(Proj { head, field })))
}
