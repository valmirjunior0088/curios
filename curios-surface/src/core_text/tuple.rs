//! A tuple type, a tuple, and a projection.
//!
//! **A tuple type is `{a: A, B}`** and **a tuple `(x, y)`**, `()` the empty one. **`(h).0` builds a tuple's projection**, and a projection out of a declared record states the record and the field's place, `#{field = Struct(/Pair/Pair, 0)} (h).0`.

use {
    super::{
        Fields, LabelRead, ReadError, Reader, called, core_read, field_read, malformed, numeral,
        proving_telescope, telescope_read, term_global, term_number, tree, value, value_variant,
        word,
    },
    crate::{CoreText, Frame, Printable, Rendered, TupleField, TupleTypeParam, member_binder, sub},
    curios_common::Plicity,
    curios_core::{Field, Proj, Subterm, Telescope, Term, Tuple, TupleType},
};

/// A tuple type: each field's type, under its label where it has one a reader wrote or a later field reads.
pub fn tuple_type_written<T: Printable, D: Rendered>(
    TupleType { telescope }: TupleType<T>,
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
        let word = named.then(|| crate::Label::from(frame.spelling.label(&label)));
        fields.push(TupleTypeParam {
            binder: member_binder(Plicity::Explicit, core, word),
            func_params: None,
            type_,
        });
        cursor.advance(T::free_var(&label));
    }
    frame.mint.note_tuple_labels(&labels);

    tree(crate::Subterm::TupleType(crate::TupleType { fields }))
}

/// A tuple: each field's value; the printer writes a lone one before a comma, which no parenthesized term ends with.
pub fn tuple_written<T: Printable, D: Rendered>(
    Tuple { fields }: Tuple<T>,
    frame: Frame<'_, D>,
) -> crate::Term<D> {
    let fields = fields
        .into_iter()
        .map(|field| TupleField {
            label: None,
            func_params: None,
            value: sub(field, frame),
        })
        .collect();

    tree(crate::Subterm::Tuple(crate::Tuple { fields }))
}

/// A projection: its head, then the slot it reads, under the record it reads where it is a structure's.
pub fn projection_written<T: Printable, D: Rendered>(
    Proj { head, field }: Proj<T>,
    frame: Frame<'_, D>,
) -> crate::Term<D> {
    let read = |field: crate::Field<D>| {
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
        .map(|field| {
            if let Some(never) = &field.func_params {
                match *never {}
            }
            let label = LabelRead::member(field.binder.as_ref(), field.type_.span())?;

            Ok((Plicity::Explicit, label, &field.type_))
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

/// A tuple: each field's value.
pub fn tuple_read(
    crate::Tuple { fields }: &crate::Tuple<CoreText>,
    reader: &mut Reader<'_>,
) -> Result<Term, ReadError> {
    let fields = fields
        .iter()
        .map(|field| field_read(field, reader))
        .collect::<Result<_, _>>()?;

    Ok(Term::from(Subterm::Tuple(Tuple { fields })))
}

/// A projection: a tuple's slot, `(h).0`, and a structure's, which `field` states.
pub fn projection_read(
    crate::Proj { head, field }: &crate::Proj<CoreText>,
    fields: &mut Fields<'_>,
    reader: &mut Reader<'_>,
) -> Result<Term, ReadError> {
    let head = core_read(head, reader)?;
    let index = match field {
        crate::Field::Index(index) => *index,
        crate::Field::Label(never) => match *never {},
    };
    let field = match fields.take("field") {
        None => Field::Tuple(index),
        Some(value) => match value_variant(value)? {
            ("Struct", held) => match held.as_slice() {
                [record, place] => Field::Struct(
                    term_global(record).ok_or_else(|| malformed("a structure's name", value))?,
                    term_number(place)
                        .and_then(|slot| usize::try_from(slot).ok())
                        .filter(|slot| *slot == index)
                        .ok_or_else(|| malformed("the slot the projection reads", value))?,
                ),
                _ => return Err(malformed("`Struct(/R, n)`", value)),
            },
            _ => return Err(malformed("`Struct(/R, n)`", value)),
        },
    };

    Ok(Term::from(curios_core::Subterm::Proj(Proj { head, field })))
}
