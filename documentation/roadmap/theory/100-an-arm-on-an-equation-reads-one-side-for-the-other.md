# An arm on an equation reads one side for the other

**`/std` still copies by hand the goals its matches would read.** A match on an equation reads its right side as its left ([An arm is checked in a context specialized by index inversion](../../design/theory/an-arm-is-checked-in-a-context-specialized-by-index-inversion.md)), and `/std` transports by `Eq/subst`, whose motive is the goal once more with a variable where the equated term was. **Its next step is a delivery**, stage 2.

## What is wrong today

- **A motive says again what the goal says.** `/std` applies `Eq/subst` 255 times outside its tests. 145 of them, written as a match on the same equation, are taken by both checkers.
- **A motive that carries a proof is written over a function.** At six sites, `Bytes/drop/again` and `window`, `Str`, `Str/At` and twice in `Str/search`, the goal holds a proof whose type names the moved term, so the motive is a function of that proof and the transport is applied to it. A seventh, in `Map/digits`, is between two variables and needs neither.

## What is known

- **What stays a transport** is a site whose goal does not show the term. Met: a term standing behind a definition the goal is not opened through, as `Node/entries(m.root)` does behind `Map/to_list(m)`; a place that states no type, a `let` with no annotation or a match's own scrutinee; and a goal that waits on a metavariable when the match is read, as `Eq/trans`'s second proof waits on its middle term.
- **The count is taken with nothing refused.** A refused declaration withholds every declaration that reads it, so beside one refusal in `Nat/and` a check of `/std` is silent on the sites of `Map` no checker read.

## Settled

- **Every site that can be a match is one** (the user, 2026-12-14). A transport that is the whole of a body is written `let refl() = p;` before what follows, and one inside an expression `match p | refl() => … end`.
- **The equation is named where the motive was what stated it**: `prove()` alone as a match's scrutinee has no proposition to prove, so it is written `prove(@Eq()(h, k))`.

## Stages

2. **`/std` drops the motives the arm states.** The seven functions of a proof among them. Check: `/std`, its tests and the corpus check with no lint, and each checker's time over `/std` is read after.

## Verification and retirement

The stage's check. The two specifications that cite this one cite the decision on inversion instead, and this file is deleted.
