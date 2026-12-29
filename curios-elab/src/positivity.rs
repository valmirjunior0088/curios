//! The elaborator's driver for the shared strict-positivity analysis.
//!
//! The analysis itself lives in `curios-analysis/src/positivity.rs` (see that module for the rule and its rationale) and is run by both checkers; what belongs here is the driving: which declarations are analyzed (the ones a declaration declares, as it is published), where the vectors are persisted (the registry entries, which a stored unit carries), and how a refusal is rendered (an [`Error`] naming the offending part).

use {
    super::{Context, Error, Published, children},
    curios_analysis::{Analyzed, PositivityRefusal, positivity_vectors},
    curios_common::recurse,
    curios_core::{FuncType, Global, Polarity, StructDecl, Subterm, Term},
    curios_tracing::profile,
    std::collections::{BTreeMap, HashSet},
};

/// Reject the `induct` and `struct` entries `published` declares where they are not strictly positive, and record each one's parameter polarities on its registry entry.
///
/// Runs on a published declaration, so the telescopes the analysis reads are final and meta-free, and over that declaration's entries alone: a group's formers are one item, so the families that name one another are analyzed together. Anything the walk reaches outside them belongs to a declaration that finished before this one — a predecessor unit's, or one of this unit that this one reads — whose vector was written as it was published and answers from this context's registry. Sound because a finished declaration cannot mention this one, so no cycle crosses the boundary.
///
/// The vector is written here and nowhere else: no pass over a unit decides it again, and a recompile leaves a reused declaration's as its baseline published it.
pub fn decide_polarities(context: &mut Context, published: &Published) -> Result<(), Error> {
    if published.induct_decls.is_empty() && published.struct_decls.is_empty() {
        return Ok(());
    }

    profile!("decide_polarities");
    let inducts = published
        .induct_decls
        .iter()
        .cloned()
        .collect::<BTreeMap<_, _>>();
    let structs = published
        .struct_decls
        .iter()
        .cloned()
        .collect::<BTreeMap<_, _>>();
    // These are this declaration's own; every other was analyzed as it was published, and its vector rides its registry entry.
    let vectors =
        positivity_vectors(context, Analyzed::of(&inducts, &structs)).map_err(|refusal| {
            match refusal {
                // Placed at the offending part's type as written, where the published telescope kept its position.
                PositivityRefusal::NotPositive(refusal) => {
                    let written = refusal.type_.extent();
                    let of_a_value = refusal.polarity == Polarity::Mixed
                        && is_a_values(context, &refusal.type_, &refusal.name);

                    Error::not_strictly_positive(
                        refusal.name,
                        refusal.part,
                        refusal.type_,
                        refusal.polarity,
                        of_a_value,
                    )
                    .at_opt(written)
                }
                PositivityRefusal::HoldsItself(refusal) => {
                    let written = refusal.type_.extent();

                    Error::holds_itself(refusal.name, refusal.part, refusal.type_).at_opt(written)
                }
                PositivityRefusal::Unfinished { name, error } => error.in_declaration([name]),
            }
        })?;

    // Written on the entry the context published, consed as every entry a declaration reads is (`Context::publish`), and not on the one handed in, which keeps the positions a refusal above is placed by.
    for (name, vector) in vectors {
        if let Some(declaration) = context.induct_decl(&name).cloned() {
            context.update_induct(&name, declaration.with_polarities(vector));
        } else if let Some(declaration) = context.struct_decl(&name).cloned() {
            context.update_struct(
                &name,
                StructDecl {
                    polarities: vector,
                    ..declaration
                },
            );
        }
    }

    Ok(())
}

/// Whether the declaration `name` stands in `type_` in what a call answering a value takes, and neither left of an arrow nor in an argument of a call answering a type: `Holds(small(@T, l))`, and neither `Fn(T)` nor `odd(T, l)` that is a proposition. A type parameter in its place is read inside the second and not inside the first, so a structure over one may hold the first alone.
///
/// Read off the calls as they are written, for a report's way round: a type that computes another out of what it is handed may use the parameter strictly all the same, and is told no way.
fn is_a_values(context: &Context, type_: &Term, name: &Global) -> bool {
    let mut read = HashSet::new();
    let mut taken = false;
    let handed = handed_to_a_type(context, type_, name, false, &mut read, &mut taken);

    taken && !handed
}

/// Whether `name` stands in `part`, or `part` in what a call answering a type is handed, or left of an arrow, where `within`, `taken` told of each call answering a value that takes it, which is read no further.
fn handed_to_a_type(
    context: &Context,
    part: &Term,
    name: &Global,
    within: bool,
    read: &mut HashSet<(usize, bool)>,
    taken: &mut bool,
) -> bool {
    if !read.insert((part.identity(), within)) {
        return false;
    }
    let within = match &**part {
        Subterm::InductType(family) if family.name == *name => return within,
        Subterm::StructType(record) if record.name == *name => return within,
        // Left of an arrow is no place for the structure's parameter either.
        Subterm::FuncType(FuncType { telescope }) => {
            let domains = (0..telescope.len()).filter_map(|index| telescope.entry_type(index));

            return domains
                .map(|domain| (domain, true))
                .chain([(telescope.terminal(), within)])
                .any(|(part, within)| {
                    recurse(|| handed_to_a_type(context, part, name, within, read, taken))
                });
        }
        Subterm::Apply(call) => match &*call.head {
            Subterm::Instance(head) => {
                let answers_a_type = context
                    .declared_type(&head.name)
                    .is_some_and(|type_| type_.ends_in_sort());
                if !answers_a_type {
                    *taken |= part.reaches().contains(name);
                    return false;
                }
                true
            }
            _ => within,
        },
        _ => within,
    };

    children(part)
        .iter()
        .any(|child| recurse(|| handed_to_a_type(context, child, name, within, read, taken)))
}
