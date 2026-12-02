//! Which steps a run takes, and in what order.
//!
//! **A run is what was asked and everything it runs after.** Asking for a group asks for every step it holds, and the command line's flags choose none of them. Each step brings what it requires and the producer of each file it consumes, and those bring theirs, so the schedule is the whole closure, known before anything runs.
//!
//! **Order is the order things are written, after what they run after.** A step is placed once everything it runs after is, and otherwise in the order the tree reaches it: an asked group's steps as its file writes them, a step's requirements as its `requires` lists them. So the handoff runs its subjects in the order it names them, and nothing about a step's place needs stating beyond what it reads.

use crate::{Name, Tree};

#[cfg(test)]
mod tests;

/// The steps a run of `asked` performs, by their place in [`Tree::steps`], in the order it performs them.
pub fn schedule(tree: &Tree, asked: &Name) -> Vec<usize> {
    let mut ordered = Vec::new();
    for step in tree.steps_of(asked) {
        place(tree, step, &mut ordered);
    }

    ordered
}

/// Place `step` after everything it runs after, each in the order `step` names it. The reader refuses a cycle, so the walk ends.
fn place(tree: &Tree, step: usize, ordered: &mut Vec<usize>) {
    if ordered.contains(&step) {
        return;
    }
    for other in tree.prerequisites(step) {
        place(tree, other, ordered);
    }
    ordered.push(step);
}
