# A checker refuses what it cannot find

This is a wart on a critical path: at six places of the trusted base, something that is not found is read as an answer, and the answer leans towards accepting. At a seventh, a refusal is read as an answer too. Each is guarded from elsewhere, as it says below, and none is shown to admit anything: each was read, and nothing was run. The rule they depart from stands. [The soundness board](../../design/soundness/the-soundness-board.md) has blindness refuse everywhere but the places it lists, none of them one of these, and has every exhaustion propagate. [An independent certifier re-checks what the elaborator accepts](../../design/soundness/an-independent-certifier-re-checks-what-the-elaborator-accepts.md) has the certifier fail closed on a shape it does not anticipate. A guard that stands elsewhere can go with no one reading what rested on it, so each place is fixed whether or not it can be reached (decided by the user on 2026-12-01).

**Its next step is stage 1, a delivery nothing holds back.** Each of the six names the `False` it might reach. The claim covers a module written by hand, which the elaborator never sees, so a place in the certifier alone is as grave as one both checkers read.

## What is wrong today

- **A definition nothing classified is total.** `Totals::totality` (`curios-cert/src/obligation.rs`) answers `Total` for a name with no verdict. A walk records the verdicts short of `Total` alone, so a name it never classified and one it found total are told apart by nothing.
  - `Totality`'s own documentation says "a definition whose classification is unknown is `Partial`" (`curios-core/src/definitions.rs`), and that of `Totals` names the danger: a proof "read against a set the name is absent from" would "pass as total".
  - The certifier reads a missing verdict in two more ways, both in `curios-cert/src/baseline.rs`: as `Total` in `read_digest`, and as `Partial` where a settled declaration is compared with the baseline's. Every other reader there expects one (`ANSWERS`).
  - `Certifier::definition_encloses_partial` (`curios-cert/src/certifier/calls.rs`) answers that a definition it never checked encloses no group that fails to descend. `Certifier::member_encloses_partial`, beside it, answers that such a member does, "which is the refusing direction".
  - *Its guard*: a name an item reaches before it is defined is refused, so what an item mentions is classified before it. *The `False` it might reach*: a proof that does not end, accepted as total.
- **A variable with no type fits any value.** `fits_its_variable` (`curios-analysis/src/invert.rs`) keeps a solution from lowering a type's universe, and answers that the value fits where the judge holds no type for the variable. `field_fits`, below it, answers that nothing fits a field whose type it cannot read. Both checkers read both.
  - *Its guard*: each case either checker inverts has its binders' types assumed first. `curios-elab/src/suggest.rs`, which proposes the constructors that fit a goal, assumes none, so its binders are answered by the miss each time. It decides no verdict.
  - *The `False` it might reach*: a `Type 1` lowered to `Type 0` by a solution, and Hurkens' paradox over it.
- **An offset below zero is zero.** `Extremum::offset_by` (`curios-core/src/lattice.rs`), which both checkers fold `min` and `max` by, reads a negative offset under a `Nat` as zero, as one "none a caller builds".
  - *Its guard*: the arithmetic of its three calls. One takes the least offset off each, one adds it back, and one adds two offsets a term carries. *The `False` it might reach*: two numbers held one.
- **A part of unknown length has none.** `FreeMonoid::locate` (`curios-core/src/reduce/intrinsic/free_monoid.rs`), which both checkers find the part an update rewrites by, counts a part it cannot measure as empty, which moves every position after it.
  - *Its guard*: it runs only where the whole is measured, and what measures the whole (`FreeMonoid::measure`) and what takes it apart (`FreeMonoid::concatenated`, both `curios-core/src/free_monoid.rs`) agree on its parts, as two walks written apart. *The `False` it might reach*: an update folded in at the wrong part, and two sequences held one.
- **A parameter its instance has no argument for stays as it is.** `instantiate_universes` (`curios-core/src/scope.rs`), which instantiates every term, leaves a level parameter past the instance's levels, and a sort parameter past its sorts or at an instance that states none (`Quality::instantiate`, `curios-core/src/universe.rs`). Left so, it names the reader's own parameter of that index, which the certifier's `universe_escape` (`curios-cert/src/recheck.rs`) calls "a capture". `Level::instantiate` refuses such a parameter, and is not what a term is instantiated by.
  - *Its guard*: a declaration is refused where it names a parameter past its own count (`universe_escape`, `open_sort`), and an instance where its counts are not its declaration's (`UniverseContext::check_instance`). Whether that second check stands ahead of each call of `instantiate_universes` was not traced. *The `False` it might reach*: a level or a sort of the reader's taken for the declaration's, so that a `Type 1` is read as a `Type 0`, or data as a proof.
- **A judgment with no reads recorded read nothing.** The record a walk files (`curios-cert/src/recheck.rs`), whole or revised over a baseline, takes a definition whose reads are missing for one that read nothing (`unwrap_or_default`, twice). Nothing it rests on is then asked of it again, so a later walk takes its verdict whatever has changed.
  - *Its guard*: the walk records the reads of each item it judges, adopts or takes from a cabinet. *The `False` it might reach*: a verdict kept past a change to what it rests on.
- **A proof that could not be asked about is none.** `bears_proof(…).unwrap_or(false)`, at four places (`curios-cert/src/certifier/module.rs` and `stating.rs`, twice each), reads any refusal as that a value is no proof, a spent budget among them, which concludes from an unfinished computation. It seems only to make a judgment stricter, and is not shown to.

## Open

- What each miss becomes where it can still arise: a refusal of the declaration under judgment, or a value its reader has to answer. It is never an answer that the lookup makes up.
- How an item's own names are told from one nothing classified, since the first have no verdict until their item closes (`Totals::close`).
- Whether the folds' two, `offset_by` and `locate`, can take what cannot miss, an offset that is a `Natural` and parts handed over with their lengths, so that neither miss can be written.
- What the search did not read. It took the trusted base's code, its tests left out, for the forms that commonly answer a miss, `unwrap_or` and its kind, `map_or`, `is_none_or` and a catch-all with a fixed answer, and read those that looked able to move a verdict. It read the errors dropped in `curios-cert` and `curios-analysis` that looked able to, and none dropped in `curios-core`, `curios-num` or `curios-algebra`. It read no `_ => None`, no `is_some_and` and no early return as a form of its own.

## Stages

Each begins by attacking its place, with a module in Curios/Core or a fold put to the checkers that read it, built to meet the miss. One admitted at `False` is filed as a ticket before its fix, and otherwise the attack that came nearest lands as a test. The fix lands whatever the attack finds. Each stage's check is that the miss is refused, by a test made to meet it, or can no longer be written, and that no verdict of `/std` moves.

1. **A missing verdict.** Every name a walk classifies is recorded, a total one included, and a name with no verdict is refused. The three readers in `baseline.rs` and `calls.rs` that answer a miss of their own take the same one.
2. **A variable with no type.** `suggest.rs` assumes its binders' types, as a written arm does, and then a variable with none fits nothing.
3. **The folds' two.** `offset_by` and `locate`, as *Open* settles them.
4. **A parameter with no argument.** `instantiate_universes` refuses a level or a sort parameter its instance has no argument for, as `Level::instantiate` does a level.
5. **A judgment with no reads.** A record is filed only of a definition whose reads were taken.
6. **A proof that could not be asked about.** An exhaustion propagates, and each other refusal is answered as its reader states.

## Verification and retirement

Each stage's check holds, and `/std`'s stored images are the bytes they were but where a stage says what moves. Both decisions stand as they are. The specification is retired with the documentation of each place stating what a miss does there.
