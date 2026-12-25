//! A local `let` block.
//!
//! **`let x: T = v; tail` builds a block**, and consecutive `let`s one block of them all, as Core holds them; a block whose tail is a block of its own writes it between parentheses, since a run of statements reads as one.

use {
    super::{Fields, LabelRead, ReadError, Reader, core_read, stated_proofs, tree, value_bool},
    crate::{
        CoreText, DecoratorField, Frame, Label, LetBinding, LetSignature, Pattern, Printable,
        Rendered, Slot, label_terms, sub,
    },
    curios_core::{Free, Let, Many, Scope, Subterm, Term},
};

/// One binding of a block: its word, or `_` where it has none, under what the decorator states of its label, its type and its value.
fn binding<D: Rendered>(
    core: Vec<DecoratorField<D>>,
    word: Option<String>,
    type_: crate::Term<D>,
    body: crate::Term<D>,
) -> LetBinding<D> {
    LetBinding {
        binder: Slot::of(core, word.map(Label::from)).into(),
        signature: LetSignature::Name {
            type_: D::stated(type_),
            body,
        },
    }
}

/// A block: each binding under the ones before it, then its tail. A block in the tail would read as more of this one, so it stays a block of its own.
pub fn let_written<T: Printable, D: Rendered>(
    block: Let<T>,
    frame: Frame<'_, D>,
) -> crate::Term<D> {
    let (bindings, tail) = block.into_parts();
    let mut cores = tail.label_iter().map(|label| frame.label_fields(label));
    let labels = frame.labels(tail.label_iter());
    let terms = label_terms(&labels);
    let terms = terms.iter().collect::<Vec<_>>();
    let written = bindings
        .iter()
        .enumerate()
        .map(|(index, each)| {
            let type_ = each.type_().instantiate(&terms[..index]);
            let value = each.value().instantiate(&terms[..index]);
            binding(
                cores.next().expect("a block labels each of its bindings"),
                frame.spelling.word(&labels[index]),
                sub(type_, frame),
                sub(value, frame),
            )
        })
        .collect::<Vec<_>>();
    let tail = sub(tail.open(&terms), frame);
    let block = crate::Let::over(written, tail, |_| false);

    tree(crate::Subterm::Let(block))
}

/// A run of `let` statements and its tail: consecutive bindings are one block, and a block written between parentheses one of its own.
pub fn let_read(
    crate::Let { bindings, tail }: &crate::Let<CoreText>,
    reader: &mut Reader<'_>,
) -> Result<Term, ReadError> {
    block_read(bindings, &mut Vec::new(), tail, reader)
}

/// Whether a group's decorator states that it descends: `#{descends = true}`.
pub fn descends_read(fields: &mut Fields<'_>) -> Result<bool, ReadError> {
    Ok(fields
        .take("descends")
        .map(value_bool)
        .transpose()?
        .unwrap_or(false))
}

/// A block's bindings from `bindings` on, each type and value read under the bindings before it, which `read` holds; then what follows the block under all of them.
fn block_read<'t>(
    bindings: &'t [LetBinding<CoreText>],
    read: &mut Vec<(Free, LabelRead<'t>, Term, Term)>,
    tail: &crate::Term<CoreText>,
    reader: &mut Reader<'_>,
) -> Result<Term, ReadError> {
    let Some((binding, later)) = bindings.split_first() else {
        let tail = core_read(tail, reader)?;
        return Ok(block(std::mem::take(read), tail));
    };
    let (label, type_, value) = binding_parts(binding)?;
    let type_ = core_read(type_, reader)?;
    let value = core_read(value, reader)?;
    reader.binding(&[label], |reader, frees| {
        read.push((frees[0], label, type_, value));
        block_read(later, read, tail, reader)
    })
}

/// A binding's label, type and value, as Curios/Core writes one: `let x: T = v`.
fn binding_parts<'t>(
    binding: &'t LetBinding<CoreText>,
) -> Result<
    (
        LabelRead<'t>,
        &'t crate::Term<CoreText>,
        &'t crate::Term<CoreText>,
    ),
    ReadError,
> {
    let label = match &binding.binder {
        Pattern::Binder(binder) => LabelRead::binder(binder)?,
        Pattern::Wildcard(blank) => LabelRead::blank(blank)?,
        Pattern::Tuple(never) | Pattern::Struct(never) | Pattern::Variant(never) => match *never {},
    };
    match &binding.signature {
        LetSignature::Name { type_, body } => Ok((label, type_, body)),
        LetSignature::Func(never) | LetSignature::Lambda(never) => match *never {},
    }
}

/// One block of `items`, each closed over the bindings before it, over `tail` closed over all of them, which stays a node of its own where it is a block: a block written as a tail is one the text wrote apart. Its binders state whether each binds a proof where an item's label states one does.
fn block(items: Vec<(Free, LabelRead<'_>, Term, Term)>, tail: Term) -> Term {
    let binders = items
        .iter()
        .map(|(binder, _, _, _)| binder)
        .collect::<Vec<_>>();
    let labels = items
        .iter()
        .map(|(_, label, _, _)| *label)
        .collect::<Vec<_>>();
    let closed = |term: &Term, count: usize| match count {
        0 => term.clone(),
        _ => Scope::close(Many(count), &binders[..count], term.clone())
            .body()
            .clone(),
    };
    let bindings = items
        .iter()
        .enumerate()
        .map(|(index, (_, _, type_, value))| {
            curios_core::LetBinding::new(closed(type_, index), closed(value, index))
        })
        .collect();
    let tail = Scope::close(Many(binders.len()), &binders, tail);
    let tail = match stated_proofs(&labels) {
        Some(proofs) => tail.with_proofs(&proofs),
        None => tail,
    };

    Term::from(Subterm::Let(Let::new(bindings, tail)))
}
