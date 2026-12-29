//! The attempts made at one declaration, or at the entry, for how its matches are written ([`WrittenAs`]).
//!
//! The first attempt writes each second match as what is read of its scrutinee says, and each match on an equation at its goal as the text has it. Where that is why a recursion is not shown to end, or may be why a text is refused, it is attempted again with them written otherwise, and what stands is the attempt that mends it. Where none does, what stands is the first, or, of a text that is refused, the attempt that is told (`Told`).

use {
    crate::{Context, Error, WrittenAs, other_ways},
    curios_core::{Exhaustion, Extent, Global},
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
    /// As the one that is told (`Told`), no further one having stood, so that what stands and what is reported is what that one came to.
    Last(WrittenAs),
}

/// What an attempt came to, as far as whether another is made follows from it.
pub enum CameTo<'e> {
    Accepted,
    /// It wrote a goal, and its report is of what its author wrote.
    Goals,
    Refused(&'e Error),
}

/// The attempt that is told where every one is refused: the first, or a further one that got past the place the one told before it stopped at, whose refusal is then of what is left to mend.
#[derive(Clone, Copy, Default)]
struct Told {
    written: WrittenAs,
    /// The place it was refused at. `None` where the refusal has none, or where the attempt had settled a term that holds it: the refusal then came later than that place, and no attempt that settles the place is known to have mended it.
    stopped: Option<Extent>,
}

impl Told {
    /// The attempt under way, `written` so and refused by `error`.
    fn of(context: &Context, written: WrittenAs, error: &Error) -> Self {
        Self {
            written,
            stopped: error
                .innermost_extent()
                .filter(|at| !context.has_settled(at)),
        }
    }
}

/// The attempts made at one declaration, or at the entry.
pub struct Turns {
    turn: Turn,
    told: Told,
    /// The ways it is still to be attempted in, the first of them last.
    ways: Vec<WrittenAs>,
    /// Whether the first was refused, which a further one mends unless it is refused as well.
    refused: bool,
    /// Whether its matches read apart are among the ways: asked of a recursion alone, which a text refused in its body is not known to be until it is mended there.
    apart: bool,
    /// Whether a further attempt spent the budget, which a refusal that stands says ([`Turns::told`]).
    ran_out: bool,
    /// Whether a scrutinee was too long to compute for a further way to be weighed by it, or a further attempt was refused beside a guard that was, which a refusal that stands says where it names no such guard itself.
    unread: bool,
}

impl Turns {
    /// None made yet.
    pub fn new() -> Self {
        Self {
            turn: Turn::First,
            told: Told::default(),
            ways: Vec::new(),
            refused: false,
            apart: false,
            ran_out: false,
            unread: false,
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
            Turn::Last(written) => context.attempt_again(written),
        }
    }

    /// Whether the attempt under way, which came to `came`, gives way to another, whose turn it then is.
    ///
    /// **The first gives way where a match of it can be written otherwise** ([`other_ways`]) and it is a recursion not shown to end, or is refused. One that wrote a goal does not, nor does one that needed a declaration, which is made again whole. One refused for a spent budget alone is not attempted again, since that says nothing of how a match is written. A bound or a case refused beside a guard too long to compute is ([`Error::is_only_spent`]): written otherwise, it may need none of it.
    ///
    /// **A text that is refused is attempted in one way after another, each keeping what the ones before it changed**: so once for each way, and never for each set of them.
    ///
    /// **Whether a further one stands follows from what it is made for.** Made for a refusal, it stands unless it is refused itself: a recursion it accepts may be one not shown to end, as any accepted at first may, and a goal it comes to is what its author has left to write. One such is then read apart in its turn, where that is what may show it to end, and stands otherwise; and so is one refused for having no value, which a recursion shown to end needs none of. Made because a recursion is not shown to end, it stands only where it is accepted and its recursion is shown to end; and where it alone lends a name, the recursion is read apart after it. What one was refused for is told only where every one is refused and it got furthest (`Told`).
    pub fn give_way(&mut self, context: &mut Context, came: CameTo<'_>) -> bool {
        if !context.needs_nothing() {
            return false;
        }
        // Known only now to be a recursion not shown to end, its body having been refused before, or to lend a name, which a call computed for this attempt does: the way that may show it to end was not offered.
        let apart = matches!(self.turn, Turn::Further(WrittenAs::Computed))
            && !self.apart
            && context.is_undescended()
            && other_ways(context, false, &mut self.unread).contains(&WrittenAs::Apart);
        match (self.turn, &came) {
            (Turn::Last(_), _) | (Turn::First, CameTo::Goals) => return false,
            (_, CameTo::Accepted) if !context.is_undescended() => return false,
            (Turn::First, CameTo::Refused(error))
                if !context.is_undescended() && error.is_only_spent() =>
            {
                return false;
            }
            (Turn::First, _) => {
                if let CameTo::Refused(error) = &came {
                    self.refused = true;
                    self.told = Told::of(context, WrittenAs::default(), error);
                }
                self.ways = other_ways(context, self.refused, &mut self.unread);
                self.apart = self.ways.contains(&WrittenAs::Apart);
                self.ways.reverse();
                if self.ways.is_empty() {
                    return false;
                }
            }
            (Turn::Further(_), CameTo::Refused(error)) if error.is_only_spent() => {
                self.ran_out = true;
            }
            (Turn::Further(written), CameTo::Refused(error)) => {
                self.unread |= error.is_exhausted();
                if self.told.stopped.is_some_and(|at| context.has_settled(&at)) {
                    self.told = Told::of(context, written, error);
                }
            }
            // It takes the first's place: accepted, and not shown to end.
            (Turn::Further(_), CameTo::Accepted) if apart && self.refused => {
                self.refused = false;
                self.told = Told {
                    written: WrittenAs::Computed,
                    stopped: None,
                };
                self.ways.clear();
            }
            (Turn::Further(_), CameTo::Accepted | CameTo::Goals) if self.refused => return false,
            (Turn::Further(_), CameTo::Accepted | CameTo::Goals) => {}
        }
        if apart {
            self.apart = true;
            self.ways.push(WrittenAs::Apart);
        }
        // What was asked to answer may itself have read something unfinished, or been overtaken: the attempt is then void.
        if !context.needs_nothing() || context.is_cut_short() {
            return false;
        }
        self.turn = self
            .ways
            .pop()
            .map_or(Turn::Last(self.told.written), Turn::Further);

        true
    }

    /// `error`, the refusal that stands, saying so where the budget is why a further attempt was not made or does not stand. One that names a guard too long to compute has said as much, unless a further attempt spent the budget on something else.
    pub fn told(&self, error: Error) -> Error {
        match self.ran_out || (self.unread && !error.is_exhausted()) {
            true => error.ran_out(),
            false => error,
        }
    }
}
