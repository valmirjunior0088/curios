//! A function type, a function and a call.
//!
//! **A function is written as it binds**, its parameters under their marks — `@x`, `use w` — each over the domain Core holds for it, and a type former's η-form as the lambda it is. **A call is its head and its arguments under their marks**, the head parenthesized where it is a lambda or carries a decorator of its own.

use {
    super::{LabelRead, ReadError, Reader, call, core_read, stated_proofs, tree, word},
    crate::{
        CoreText, Frame, Pattern, Printable, Rendered, call_arguments, lambda_parameters,
        parameter_types, sub,
    },
    curios_common::{Plicity, recurse},
    curios_core::{
        Apply, Bound, FormerEta, Free, Func, FuncType, Subterm, Telescope, Term, Universes,
        former_eta,
    },
};

/// A function type: its parameters, then what it returns.
pub fn function_type_written<T: Printable, D: Rendered>(
    FuncType { telescope }: FuncType<T>,
    frame: Frame<'_, D>,
) -> crate::Term<D> {
    tree(crate::Subterm::FuncType(signature_written(
        &telescope, frame,
    )))
}

/// The parameters of `signature` and what it ends in, as a function type writes them and a `foreign` states what a call of it takes and answers.
pub fn signature_written<T: Printable, D: Rendered>(
    signature: &Telescope<T, T>,
    frame: Frame<'_, D>,
) -> crate::FuncType<D> {
    let plicities = signature.marks();
    let mut params = Vec::with_capacity(signature.len());
    let output = parameter_types(signature.cursor(), &plicities, frame, &mut params);

    crate::FuncType { params, output }
}

/// A function: its parameters, always between parentheses, each over its domain in Curios/Core, then its body.
pub fn function_written<T: Printable, D: Rendered>(
    Func { telescope }: Func<T>,
    frame: Frame<'_, D>,
) -> crate::Term<D> {
    // A reader is shown a type former's η-form as the former it stands for, the lambda a reader would contract anyway.
    if !frame.core_text()
        && let Some(former) = former_eta(&telescope)
    {
        return former_written(former, frame);
    }
    let plicities = telescope.marks();
    let mut params = Vec::with_capacity(telescope.len());
    let body = lambda_parameters(telescope.cursor(), &plicities, frame, &mut params);

    tree(crate::Subterm::Func(crate::Func { params, body }))
}

/// A type former a lambda is the η-form of, as a reader writes it: its name alone where the binders took every argument, and its call over what they left otherwise, each argument under the declaration's mark.
fn former_written<T: Printable, D: Rendered>(
    former: FormerEta<T>,
    frame: Frame<'_, D>,
) -> crate::Term<D> {
    match former {
        FormerEta::Intrinsic(name) => word(frame.spelling.intrinsic_symbol(&name.into())),
        FormerEta::Nominal(name, prefix, arity) => {
            let marks = frame.spelling.nominal_marks(&name, arity);
            let reference = T::instance(name, Universes::default());
            let term = match prefix.is_empty() {
                true => reference,
                false => T::apply_marked(
                    reference,
                    prefix.into_iter().enumerate().map(|(index, argument)| {
                        let mark = match marks {
                            Some(marks) => *marks
                                .get(index)
                                .expect("a declaration marks every argument of its former"),
                            None => Plicity::Explicit,
                        };
                        (mark, argument)
                    }),
                ),
            };

            sub(term, frame)
        }
    }
}

/// A call: its head, then its arguments under their marks. The printer parenthesizes a head no call takes as it stands: a lambda, which would take the arguments into its body, and a decorated node, whose decorator would be read over the call.
pub fn apply_written<T: Printable, D: Rendered>(
    Apply { head, arguments }: Apply<T>,
    frame: Frame<'_, D>,
) -> crate::Term<D> {
    call(sub(head, frame), call_arguments(arguments, frame))
}

/// A function type: each parameter under its mark, by its word where it has one, then what it returns, each type under the parameters before it.
pub fn function_type_read(
    type_: &crate::FuncType<CoreText>,
    reader: &mut Reader<'_>,
) -> Result<Term, ReadError> {
    let telescope = signature_read(type_, reader)?;

    Ok(Term::from(Subterm::FuncType(FuncType { telescope })))
}

/// The telescope a function type writes, ending in what it returns: [`signature_written`] read back.
pub fn signature_read(
    crate::FuncType { params, output }: &crate::FuncType<CoreText>,
    reader: &mut Reader<'_>,
) -> Result<Telescope<Term>, ReadError> {
    let entries = params
        .iter()
        .map(parameter_entry)
        .collect::<Result<Vec<_>, ReadError>>()?;
    let (read, output) =
        telescope_read(&entries, reader, &mut |reader, _| core_read(output, reader))?;

    Ok(proving_telescope(
        Telescope::build_marked(read, output),
        &entries,
    ))
}

/// A function: each parameter under its mark and by its word, over its domain, then its body.
pub fn function_read(
    crate::Func { params, body }: &crate::Func<CoreText>,
    reader: &mut Reader<'_>,
) -> Result<Term, ReadError> {
    let entries = params
        .iter()
        .map(|param| {
            let label = match &param.pattern {
                Pattern::Binder(binder) => LabelRead::binder(binder)?,
                Pattern::Wildcard(blank) => LabelRead::blank(blank)?,
                Pattern::Tuple(never) | Pattern::Struct(never) | Pattern::Variant(never) => {
                    match *never {}
                }
            };
            Ok((param.plicity, label, &param.annotation))
        })
        .collect::<Result<Vec<_>, _>>()?;
    let (read, body) = telescope_read(&entries, reader, &mut |reader, _| core_read(body, reader))?;

    let telescope = proving_telescope(Telescope::build_marked(read, body), &entries);

    Ok(Term::from(Subterm::Func(Func { telescope })))
}

/// A parameter written as a function type's is, as the telescope entry it reads as: its mark, its binder's label by its word where it has one, and its type.
pub fn parameter_entry(
    param: &crate::FuncTypeParam<CoreText>,
) -> Result<TelescopeEntry<'_>, ReadError> {
    let label = LabelRead::member(param.binder.as_ref(), param.type_.span())?;

    Ok((param.plicity, label, &param.type_))
}

/// Whether each of `entries` binds a proof, where one of them states that it does.
fn entries_proofs(entries: &[TelescopeEntry<'_>]) -> Option<Vec<bool>> {
    let labels = entries
        .iter()
        .map(|(_, label, _)| *label)
        .collect::<Vec<_>>();

    stated_proofs(&labels)
}

/// `telescope`, read over `entries`, its binders stating whether each binds a proof where an entry's decorator states one does.
pub fn proving_telescope<B: Bound>(
    telescope: Telescope<B>,
    entries: &[TelescopeEntry<'_>],
) -> Telescope<B> {
    match entries_proofs(entries) {
        Some(proofs) => telescope.with_proofs(&proofs),
        None => telescope,
    }
}

/// A telescope's entry as the text writes it: its mark, its binder's label, and its type.
pub type TelescopeEntry<'t> = (Plicity, LabelRead<'t>, &'t crate::Term<CoreText>);

/// A telescope's entry as it is read: its mark, the local it is opened at, which a telescope's builder closes over, and its type.
pub type OpenedEntry = (Plicity, Free, Term);

/// What a telescope's reader reads under all of its binders, handed the entries read.
pub type Beneath<'r, R> = dyn FnMut(&mut Reader<'_>, &[OpenedEntry]) -> Result<R, ReadError> + 'r;

/// The entries of a telescope, each type read under the binders before it, then what `rest` reads under all of them.
pub fn telescope_read<R>(
    entries: &[TelescopeEntry<'_>],
    reader: &mut Reader<'_>,
    rest: &mut Beneath<'_, R>,
) -> Result<(Vec<OpenedEntry>, R), ReadError> {
    let mut read = Vec::with_capacity(entries.len());
    let rest = entries_read(entries, &mut read, reader, rest)?;

    Ok((read, rest))
}

/// [`telescope_read`] from `entries` on, the entries before them in `read`.
fn entries_read<R>(
    entries: &[TelescopeEntry<'_>],
    read: &mut Vec<OpenedEntry>,
    reader: &mut Reader<'_>,
    rest: &mut Beneath<'_, R>,
) -> Result<R, ReadError> {
    let Some(((mark, label, type_), later)) = entries.split_first() else {
        return rest(reader, read);
    };
    let type_ = core_read(type_, reader)?;
    reader.binding(&[*label], |reader, frees| {
        read.push((*mark, frees[0], type_));
        recurse(|| entries_read(later, read, reader, rest))
    })
}
