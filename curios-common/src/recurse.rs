//! The native-stack reserve every recursive walk over user data runs inside.
//!
//! A compiler stage recurses over depth the data shapes: how deeply a program nests a lambda, a module or a match, a spine erasure generates, a chain of metavariable solutions, the block nesting of an emitted module. That depth is a function of the input, so no constant bounds it. A reduction budget does not *prevent* it either — this bracket grows rather than aborting, which is the point — but it is not blind to it: the reduction entry points on both sides charge a level the native frame it takes, measured, so what a runaway walk costs in stack is part of what the budget decides. See `documentation/design/soundness/a-reduction-step-costs-what-it-builds.md`. The walks that are *not* reduction are charged nothing for the stack they take: the certifier's typing descent spends a step a judgment, whatever its depth, and this bracket is what meets that depth.
//!
//! So the recursion stays and the stack grows to fit it: [`recurse`] is that bracket, and the only place the figures are written. Why recursion rather than an explicit frame stack, and why the figures live once, are `README.md`'s decisions; how to tell a frame machine, which belongs behind this bracket as recursion, from a loop, which does not — a machine's elements mirror a function's locals — is `documentation/design/compilation/depth-is-bought-with-stack-not-with-hand-rolled-frames.md`'s.

use curios_archive::Room;

/// Native-stack headroom to keep in reserve before growing.
///
/// The *trigger*, not a cap: when less than this remains, the next [`recurse`] allocates a fresh segment. It clears the frames between two checks, since a check happens between frames and not inside one: the deepest level read is a guarded reduction level, whose recipe and figures are `curios-core`'s `FRAME_UNITS`, 17 536 bytes at the most, and this holds some sixty of them.
///
/// It is less than any thread has to begin with, Rust's own at its default two mebibytes among them: a reserve a thread could never meet would map a segment, and give it back, around every outermost guarded walk it runs, a comparison of two terms or the drop of one, which costs more than most of those walks do.
const RED_ZONE: usize = 1024 * 1024;

/// How much stack to take when the reserve runs low.
///
/// The *granularity*, not a cap either: nothing here bounds total depth, and a genuinely non-terminating walk is stopped by the reduction budget rather than by running out of stack. A larger segment means fewer allocations on a deep walk and more untouched address space on a shallow one; at this size a walk that never goes deep pays nothing, because the reserve is never taken.
const STACK_GROWTH: usize = 32 * 1024 * 1024;

/// Run `walk` with room to recurse over data-shaped depth.
///
/// Cheap enough to sit at the head of a hot recursive function: the common case is one comparison against the remaining stack. Guard the *entry point* of a recursive walk rather than each internal step — one check per level is the intent, and the segment is sized so that levels are rarely what triggers it.
///
/// **A level takes the whole frame of every function on its way round**, and a frame is as large as its function's busiest moment, whatever is still held where it recurses. Depth is gained by taking out what has ended by then, into a function of its own marked `#[inline(never)]`, and by folding in what only stands around the recursion, as a scope opened and closed does, marked `#[inline(always)]`. Natively that takes a segment later; in a page, whose engine's stack is fixed, it is how deep a program may nest.
pub fn recurse<T>(walk: impl FnOnce() -> T) -> T {
    stacker::maybe_grow(RED_ZONE, STACK_GROWTH, walk)
}

/// [`recurse`] as the room an archive's derived code recurses in, which `#[archived_recursive]` names. Its comparisons are those of a type that holds nothing: a stored table's key derives its own through the field that names it.
#[derive(PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct Recursing;

impl Room for Recursing {
    fn within<T>(walk: impl FnOnce() -> T) -> T {
        recurse(walk)
    }
}

/// Run a whole walk with a segment's worth of room, taken here unless the stack still has half of one: the bracket for the entry point of a stage, beneath which a walk goes that deep before any [`recurse`] takes another.
///
/// One mapping for the stage, where a program nested past the thread's own stack would otherwise take a segment again and again, each time one of its walks reached that depth. A walk that outgrows it still grows further through `recurse`, so nothing here bounds depth; it only decides where the first segment is taken.
pub fn grown<T>(walk: impl FnOnce() -> T) -> T {
    stacker::maybe_grow(STACK_GROWTH / 2, STACK_GROWTH, walk)
}

#[cfg(test)]
mod tests;
