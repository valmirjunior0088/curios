//! A local `let` block and a local recursive group.
//!
//! **`let x: T = v; tail` builds a block**, and consecutive `let`s one block of them all, as Core holds them; a block whose tail is a block of its own writes it between parentheses, since a run of statements reads as one. **`let f: T = b and g: U = c; tail` builds a group**, and a group of one member is that `let` under `#{node = Rec}`, a member being in scope of its own body.

use {
    super::{
        Fields, LabelRead, ReadError, Reader, Refusal, core_read, stated_proofs, tree, truth_value,
        value_bool, word_value,
    },
    crate::{
        CoreText, DecoratorField, Frame, Label, LetBinding, LetGroup, LetSignature, Pattern,
        Printable, Rendered, Slot, WordAt, label_terms, sub,
    },
    curios_core::{Free, Let, Many, Rec, RecGroup, RecMember, Scope, Subterm, Term},
};

/// One binding of a block or a group: its word, or `_` where it has none, under what the decorator states of its label, its type and its value.
fn binding<D: Rendered>(
    core: Vec<DecoratorField<D>>,
    word: Option<String>,
    type_: crate::Term<D>,
    body: crate::Term<D>,
) -> LetBinding<D> {
    LetBinding {
        word: WordAt::default(),
        binder: Slot::of(core, word.map(Label::from)).into(),
        signature: LetSignature::Name {
            type_: D::stated(type_),
            body,
        },
    }
}

/// A block: each binding under the ones before it, then its tail. A group in the tail reads on as the node it is, its several members apart from the block's lone ones, and a block there would read as more of this one, so it stays a block of its own.
pub fn let_written<T: Printable, D: Rendered>(
    block: Let<T>,
    frame: Frame<'_, D>,
) -> crate::Term<D> {
    let (bindings, tail) = block.into_parts();
    let mut cores = tail.label_iter().map(|label| frame.label_fields(label));
    let labels = frame.labels(tail.label_iter());
    let terms = label_terms(&labels);
    let terms = terms.iter().collect::<Vec<_>>();
    let groups = bindings
        .iter()
        .enumerate()
        .map(|(index, each)| {
            let type_ = each.type_().instantiate(&terms[..index]);
            let value = each.value().instantiate(&terms[..index]);
            LetGroup {
                members: vec![binding(
                    cores.next().expect("a block labels each of its bindings"),
                    frame.spelling.word(&labels[index]),
                    sub(type_, frame),
                    sub(value, frame),
                )],
            }
        })
        .collect::<Vec<_>>();
    let tail = sub(tail.open(&terms), frame);
    let block = crate::Let::over(
        groups,
        tail,
        |tail| matches!(tail.groups.as_slice(), [group, ..] if group.members.len() > 1),
    );

    tree(crate::Subterm::Let(block))
}

/// A group: each member under every member's name, then its tail; a group of one member under `#{node = Rec}`, which a block of that one binding would otherwise be, and one that states it descends under `#{descends = true}`.
pub fn rec_written<T: Printable, D: Rendered>(
    block: Rec<T>,
    frame: Frame<'_, D>,
) -> crate::Term<D> {
    let (group, tail) = block.into_parts();
    let mut cores = tail.label_iter().map(|label| frame.label_fields(label));
    let labels = frame.labels(tail.label_iter());
    let terms = label_terms(&labels);
    let terms = terms.iter().collect::<Vec<_>>();
    let members = group
        .iter()
        .cloned()
        .enumerate()
        .map(|(index, member)| {
            binding(
                cores.next().expect("a group labels each of its members"),
                frame.spelling.word(&labels[index]),
                sub(member.type_.open(&terms), frame),
                sub(member.body.open(&terms), frame),
            )
        })
        .collect::<Vec<_>>();
    let mut fields = Vec::new();
    if members.len() == 1 {
        fields.push(("node", word_value("Rec")));
    }
    if group.descends() {
        fields.push(("descends", truth_value(true)));
    }
    // What follows a group is read under it, a block as much as a group.
    let written = tree(crate::Subterm::Let(crate::Let::over(
        vec![LetGroup { members }],
        sub(tail.open(&terms), frame),
        |_| true,
    )));

    frame.decorated(fields, written)
}

/// A run of `let` statements and its tail: consecutive bindings one block, a group of several members a group whose tail is what follows it, and a block written between parentheses a block of its own.
pub fn let_read(
    crate::Let { groups, tail }: &crate::Let<CoreText>,
    fields: &mut Fields<'_>,
    reader: &mut Reader<'_>,
) -> Result<Term, ReadError> {
    match groups.split_first() {
        Some((group, rest)) if group.members.len() > 1 => {
            group_read(group, rest, tail, descends_read(fields)?, reader)
        }
        _ => statements_read(groups, tail, reader),
    }
}

/// Whether a group's decorator states that it descends: `#{descends = true}`.
pub fn descends_read(fields: &mut Fields<'_>) -> Result<bool, ReadError> {
    Ok(fields
        .take("descends")
        .map(value_bool)
        .transpose()?
        .unwrap_or(false))
}

/// A single-member group, `#{node = Rec} (let f: T = b; tail)`: the `let` whose member is in scope of its own body.
pub fn rec_read(
    operand: &crate::Term<CoreText>,
    fields: &mut Fields<'_>,
    reader: &mut Reader<'_>,
) -> Result<Term, ReadError> {
    let descends = descends_read(fields)?;
    match operand.as_subterm() {
        crate::Subterm::Let(crate::Let { groups, tail }) => match groups.split_first() {
            Some((group, rest)) => group_read(group, rest, tail, descends, reader),
            None => Err(refused(operand)),
        },
        _ => Err(refused(operand)),
    }
}

/// The refusal of what is no `let` where a group is written.
fn refused(term: &crate::Term<CoreText>) -> ReadError {
    ReadError::at(Refusal::Malformed("a group's `let`"), term.span())
}

/// `groups` and then `tail`, as the nodes they write.
fn statements_read(
    groups: &[LetGroup<CoreText>],
    tail: &crate::Term<CoreText>,
    reader: &mut Reader<'_>,
) -> Result<Term, ReadError> {
    let singles = groups
        .iter()
        .take_while(|group| group.members.len() == 1)
        .count();
    match singles {
        0 => match groups.split_first() {
            Some((group, rest)) => group_read(group, rest, tail, false, reader),
            None => core_read(tail, reader),
        },
        _ => {
            let (block, rest) = groups.split_at(singles);
            let members = block
                .iter()
                .map(|group| &group.members[0])
                .collect::<Vec<_>>();
            block_read(&members, &mut Vec::new(), rest, tail, reader)
        }
    }
}

/// A block's bindings from `members` on, each type and value read under the bindings before it, which `read` holds; then what follows the block under all of them.
fn block_read<'t>(
    members: &[&'t LetBinding<CoreText>],
    read: &mut Vec<(Free, LabelRead<'t>, Term, Term)>,
    rest: &[LetGroup<CoreText>],
    tail: &crate::Term<CoreText>,
    reader: &mut Reader<'_>,
) -> Result<Term, ReadError> {
    let Some((member, later)) = members.split_first() else {
        let tail = statements_read(rest, tail, reader)?;
        return Ok(block(std::mem::take(read), tail));
    };
    let (label, type_, value) = member_parts(member)?;
    let type_ = core_read(type_, reader)?;
    let value = core_read(value, reader)?;
    reader.binding(&[label], |reader, frees| {
        read.push((frees[0], label, type_, value));
        block_read(later, read, rest, tail, reader)
    })
}

/// A group of `group`'s members, stating that it descends where `descends`, each type and body read under every member, then what follows it under them.
fn group_read(
    group: &LetGroup<CoreText>,
    rest: &[LetGroup<CoreText>],
    tail: &crate::Term<CoreText>,
    descends: bool,
    reader: &mut Reader<'_>,
) -> Result<Term, ReadError> {
    let parts = group
        .members
        .iter()
        .map(member_parts)
        .collect::<Result<Vec<_>, _>>()?;
    let labels = parts.iter().map(|(label, _, _)| *label).collect::<Vec<_>>();
    reader.binding(&labels, |reader, frees| {
        let items = parts
            .iter()
            .zip(frees)
            .map(|((_, type_, value), free)| {
                Ok(RecMember {
                    label: *free,
                    type_: core_read(type_, reader)?,
                    body: core_read(value, reader)?,
                })
            })
            .collect::<Result<Vec<_>, ReadError>>()?;
        let tail = statements_read(rest, tail, reader)?;
        let group = RecGroup::closing(items).stating(descends);
        let tail = Scope::close(Many(frees.len()), &frees.iter().collect::<Vec<_>>(), tail);
        let block = match stated_proofs(&labels) {
            Some(proofs) => Rec::new(group.with_proofs(&proofs), tail.with_proofs(&proofs)),
            None => Rec::new(group, tail),
        };

        Ok(Term::from(Subterm::Rec(block)))
    })
}

/// A member's label, type and value, as Curios/Core writes one: `let x: T = v`.
fn member_parts<'t>(
    member: &'t LetBinding<CoreText>,
) -> Result<
    (
        LabelRead<'t>,
        &'t crate::Term<CoreText>,
        &'t crate::Term<CoreText>,
    ),
    ReadError,
> {
    let label = match &member.binder {
        Pattern::Binder(binder) => LabelRead::binder(binder)?,
        Pattern::Wildcard(blank) => LabelRead::blank(blank)?,
        Pattern::Tuple(never) | Pattern::Struct(never) | Pattern::Variant(never) => match *never {},
    };
    match &member.signature {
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
