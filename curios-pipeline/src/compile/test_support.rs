//! What a suite runs of the compile and no compile does: lowering and elaboration alone, without the rest of the fold.
//!
//! Compiled for this crate's tests alone, so no build that ships holds it.

use super::*;

/// `entrypoint` lowered, elaborated and zonked whole over `predecessors`: its declarations and the term that closes it as one module, the term checked at what `tail` judges it at, and an erasure obligation raised as the refusal a compilation makes of it. A hole nothing solved is refused as the declaration or the closing term that holds it is zonked, so a program this accepts is checked in full by everything before the certifier, and what comes back holds no metavariable.
///
/// What is in scope is neither lowered nor elaborated here: the lowering reads the predecessors' text and elaboration their Core, each by reference, and only the entry's own items are checked.
pub fn elaborate_and_zonk(
    judging: &Judging,
    predecessors: Predecessors<'_>,
    syntax: &SyntaxRegistry,
    entrypoint: &Entrypoint,
    loader: &RootSource,
    tail: EntryTail,
    observe: &mut dyn FnMut(Stage<'_>),
) -> Result<Program, CompileError> {
    let lowered = lower_entry(predecessors, syntax, entrypoint, loader, observe)?;
    elaborate_lowered(judging, predecessors, syntax, lowered, tail, observe)
        .1
        .map_err(|refused| refused.reported)
        .and_then(|elaborated| match elaborated.obligations.is_empty() {
            true => Ok(elaborated.program),
            // Raised as a compilation raises them: every one, as it reports.
            false => Err(CompileError::Failure(
                elaborated
                    .obligations
                    .into_iter()
                    .flat_map(|obligation| obligation.reported)
                    .collect(),
            )),
        })
}
