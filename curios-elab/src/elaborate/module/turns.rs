//! The attempts made at one declaration, or at the entry, for how its matches are written ([`WrittenAs`]).
//!
//! The first attempt writes each second match as what is read of its scrutinee says, and each match on an equation at its goal as the text has it. Where that is why a recursion is not shown to end, or may be why a text is refused, it is attempted again with them written otherwise, and what stands is the attempt that mends it, or the first where none does.

use {
    crate::{Context, Error, WrittenAs, other_ways},
    curios_core::{Exhaustion, Global},
    curios_tracing::sample,
};

/// The sample taken of each further attempt at a declaration or at the entry, made with its matches written otherwise.
pub const DEMAND_FURTHER: &str = "demand::further";

/// Which of its attempts an attempt is, where none was void.
#[derive(Clone, Copy)]
enum Turn {
    First,
    /// One that stands only where it mends what the first gave way for ([`Turns::give_way`]).
    Further(WrittenAs),
    /// As the first, no further one having stood, so that what stands and what is reported is what the first came to.
    Last,
}

/// What an attempt came to, as far as whether another is made follows from it.
pub enum CameTo<'e> {
    Accepted,
    /// It wrote a goal, and its report is of what its author wrote.
    Goals,
    Refused(&'e Error),
}

/// The attempts made at one declaration, or at the entry.
pub struct Turns {
    turn: Turn,
    /// The ways it is still to be attempted in, the first of them last.
    ways: Vec<WrittenAs>,
    /// Whether the first was refused, which a further one mends unless it is refused as well.
    refused: bool,
    /// Whether the budget is why a further attempt was not made or does not stand, which a refusal that stands says ([`Turns::told`]).
    ran_out: bool,
}

impl Turns {
    /// None made yet.
    pub fn new() -> Self {
        Self {
            turn: Turn::First,
            ways: Vec::new(),
            refused: false,
            ran_out: false,
        }
    }

    /// Begin the attempt whose turn it is, at the declaration declaring `names`, none for the entry.
    pub fn begin(&self, context: &mut Context, names: &[Global]) {
        match self.turn {
            Turn::First => context.attempt(names),
            Turn::Further(written) => {
                sample!(DEMAND_FURTHER, 1u64);
                context.attempt_again(written);
            }
            Turn::Last => context.attempt_again(WrittenAs::default()),
        }
    }

    /// Whether the attempt under way, which came to `came`, gives way to another, whose turn it then is.
    ///
    /// **The first gives way where a match of it can be written otherwise** ([`other_ways`]) and it is a recursion not shown to end, or is refused. One that wrote a goal does not, nor does one that needed a declaration, which is made again whole. One the budget refused is not attempted again, since the budget says nothing of how a match is written.
    ///
    /// **A text that is refused is attempted in one way after another, each keeping what the ones before it changed**: so once for each way, and never for each set of them.
    ///
    /// **Whether a further one stands follows from what it is made for.** Made for a refusal, it stands unless it is refused itself: a recursion it accepts may be one not shown to end, as any accepted at first may, and a goal it comes to is what its author has left to write. Made because a recursion is not shown to end, it stands only where it is accepted and its recursion is shown to end. What one was refused for is no error of the program's.
    pub fn give_way(&mut self, context: &mut Context, came: CameTo<'_>) -> bool {
        if !context.needs_nothing() {
            return false;
        }
        match (self.turn, &came) {
            (Turn::Last, _) | (Turn::First, CameTo::Goals) => return false,
            (_, CameTo::Accepted) if !context.is_undescended() => return false,
            (Turn::First, CameTo::Refused(error))
                if !context.is_undescended() && error.is_exhausted() =>
            {
                return false;
            }
            (Turn::First, _) => {
                self.refused = matches!(came, CameTo::Refused(_));
                self.ways = other_ways(context, self.refused, &mut self.ran_out);
                self.ways.reverse();
                if self.ways.is_empty() {
                    return false;
                }
            }
            (Turn::Further(_), CameTo::Refused(error)) => self.ran_out |= error.is_exhausted(),
            (Turn::Further(_), CameTo::Accepted | CameTo::Goals) if self.refused => return false,
            (Turn::Further(_), CameTo::Accepted | CameTo::Goals) => {}
        }
        // What was asked to answer may itself have read something unfinished, or been overtaken: the attempt is then void.
        if !context.needs_nothing() || context.is_cut_short() {
            return false;
        }
        self.turn = self.ways.pop().map_or(Turn::Last, Turn::Further);

        true
    }

    /// `error`, the refusal that stands, saying so where the budget is why a further attempt was not made or does not stand.
    pub fn told(&self, error: Error) -> Error {
        match self.ran_out {
            true => error.ran_out(),
            false => error,
        }
    }
}
