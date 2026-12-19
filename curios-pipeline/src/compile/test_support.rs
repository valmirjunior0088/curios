//! What a suite runs of the compile and no compile does: lowering and elaboration alone, without the rest of the fold.
//!
//! Compiled for this crate's tests alone, so no build that ships holds it.

use super::*;

/// `entrypoint` lowered, elaborated and zonked whole over `predecessors`: its declarations and the term that closes it as one module, the term checked at what `tail` judges it at, and an erasure obligation raised as the refusal a compilation makes of it. A hole nothing solved is refused as the declaration or the closing term that holds it is zonked, so a program this accepts is checked in full by everything before the certifier, and what comes back holds no metavariable.
///
/// What is in scope is neither lowered nor elaborated here: the lowering reads the predecessors' text and elaboration their Core, each by reference, and only the entry's own items are checked.
pub fn elaborate_and_zonk<O>(
    judging: &Judging,
    predecessors: Predecessors<'_>,
    syntax: &SyntaxRegistry,
    entrypoint: &Entrypoint,
    loader: &RootSource,
    tail: EntryTail,
    observe: &mut O,
) -> Result<Program, CompileError>
where
    O: FnMut(Stage<'_>),
{
    let lowered = lower_entry(predecessors, syntax, entrypoint, loader, observe)?;
    elaborate_lowered(judging, predecessors, syntax, lowered, tail, observe)
        .1
        .map_err(|refused| refused.reported)
        .and_then(|(program, obligations)| match obligations.is_empty() {
            true => Ok(program),
            // Raised as a compilation raises them: every one, as it reports.
            false => Err(CompileError::Failure(
                obligations
                    .into_iter()
                    .flat_map(|obligation| obligation.reported)
                    .collect(),
            )),
        })
}
