# A checker refuses what it cannot find

This is a wart on a critical path: at two places of the trusted base, a lookup that finds nothing answers as though it had found something, most of them in the direction that accepts. Each is guarded from elsewhere, as it says below, and none is shown to admit anything: each was read again at `9df8865c1` and its guard traced, and no attack was run. The rule they depart from stands. [The soundness board](../../design/soundness/the-soundness-board.md) has blindness refuse everywhere but the places it lists, none of them one of these, and [An independent certifier re-checks what the elaborator accepts](../../design/soundness/an-independent-certifier-re-checks-what-the-elaborator-accepts.md) has the certifier fail closed on a shape it does not anticipate. A guard that stands elsewhere can go with no one reading what rested on it, so each place is fixed whether or not it can be reached (decided by the user on 2026-12-01).

**Its next step is stage 4, a delivery nothing holds back, as is every stage after it.** The claim covers a module written by hand, which the elaborator never sees, so a place in the certifier alone is as grave as one both checkers read.

## What is wrong today

- **A parameter its instance has no argument for stays as it is.** `instantiate_universes` (`curios-core/src/scope.rs`), which instantiates every term, leaves a level parameter past the instance's levels, and a sort parameter past its sorts or at an instance that states none (`Quality::instantiate`, `curios-core/src/universe.rs`). Left so, it names the reader's own parameter of that index, which the certifier's `universe_escape` (`curios-cert/src/recheck.rs`) calls "a capture". `Level::instantiate` refuses such a parameter, and is not what a term is instantiated by.
  - *Its guard*: a declaration is refused where it names a parameter past its own count (`universe_escape`, `open_sort`), and an instance where its counts are not its declaration's. Every reader the certifier instantiates a declaration through checks the instance first: `check_instance` in `induct_at_params`, `struct_at` and `synth_neutral`, and `UniverseContext::stated_by` in `value_at`, the one place a definition unfolds. `a_universe_instance_narrower_than_its_scheme_is_refused` holds the plainest case. *The `False` it might reach*: a level or a sort of the reader's taken for the declaration's, so that a `Type 1` is read as a `Type 0`, or data as a proof. Lean's kernel met this class: [its arena's `constlevels` test](https://arena.lean-lang.org/test/constlevels/) is a constant unfolded at the wrong number of levels, where the official kernel took the unfolding to succeed.
- **A judgment with no reads recorded read nothing.** The record a walk files (`curios-cert/src/recheck.rs`), whole or revised over a baseline, looks each declared name's reads up in a table filled earlier, and takes a definition whose reads are missing for one that read nothing (`unwrap_or_default`, twice). Nothing it rests on is then asked of it again, so a later walk takes its verdict whatever has changed.
  - *Its guard*: the walk records the reads of every name of each item it judges, adopts or takes from a cabinet. *The `False` it might reach*: a verdict kept past a change to what it rests on.

## Decided

- **A miss is made unrepresentable where an owner already answers, and loud where a lookup stays.** An answer computed where its question is settled is handed on as a value, and not stored and asked back by name, and a lookup that stays refuses the declaration under judgment. No lookup answers a miss with a verdict it made up, in either direction.
- **`instantiate_universes` refuses a parameter its instance has no argument for**, a level as `Level::instantiate` does and a sort likewise.
- **A walk's record of a name is built where its reads are taken**, at the end of the item that settled it, so no record is assembled by looking its reads up afterwards.
- **A proof mark a budget did not answer stays no mark** (the user, 2026-12-02). [The closed machine binds a proof unreduced](../../design/compilation/the-closed-machine-binds-a-proof-unreduced.md) decides it, "a mark is a cost and never a verdict", and its reasons were weighed again and hold: an unmarked binder costs a reduction, and an unmarked `rec` member unfolds where the walk found it total. `bears_proof(…).unwrap_or(false)`, at its four places in `curios-cert/src/certifier/module.rs` and `stating.rs`, stays.
- **A sort parameter is refused by the walk that instantiates the levels** (the user, 2026-12-02). `instantiate_universes` runs the one walk that reads levels and sorts together, its sort hook fallible, and `Quality::instantiate` refuses a parameter past its arguments; `instantiate_qualities`, whose assignments are enumerated from the declaration's own count, reads a refusal as the construction bug it is.

## Stages

Each begins by attacking its place, with a module in Curios/Core or a fold put to the checkers that read it, built to meet the miss. One admitted at `False` is filed as a ticket before its fix, and otherwise the attack that came nearest lands as a test. The fix lands whatever the attack finds. Each stage's check is that the miss is refused, by a test made to meet it, or can no longer be written, and that no verdict of `/std` moves.

4. **A parameter with no argument.** `instantiate_universes` refuses a level or a sort parameter its instance has no argument for.
5. **A judgment with no reads.** A record is built at the end of the item whose reads it holds.

## Verification and retirement

Each stage's check holds, and `/std`'s stored images are the bytes they were. The decisions it cites stand as they are. The specification is retired with the documentation of each place stating what a miss does there.
