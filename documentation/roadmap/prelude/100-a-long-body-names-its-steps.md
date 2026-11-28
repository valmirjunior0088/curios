# A long body names its steps

[A body names its steps](../../../curios-prelude-build/README.md#a-body-names-its-steps), and the longest bodies of `/std` spell their steps in place, nested ten deep and more, so none reads as what it does, a step two bodies take is written twice, and a change to one step is a change inside all of it.

## What is wrong today

- **`Map`'s insertion.** `Node/insert` is 332 lines (`curios-prelude-build/std/Map/internal/Node.crs`), and `Map/insert`'s `parted` arm builds its proof inline, an `Eq/subst` carrying `Node/wedged`'s thirteen arguments across `back`. The facts of where a key parts from a node — the position `c` the keys part at, the node's digit `d` there, `full`, `apart`, `past`, `at_d` and `small_d` — travel loose through `Inserted`'s `parted` (nine fields), `wedged` and `wedge_twigs` (thirteen arguments each), `wedge_first` (fifteen), `wedge_answers` (twelve) and `wedge_count` (ten).
- **`Map`'s descent, written twice.** `Node/insert` and `Node/remove` (157 lines) each find the twig at the key's digit and its placement, rebuild a branch over a twig that still stands where the old one did (`branch_stands` with `restand`, beside `branch_answers`: `insert`'s `added` and `replaced` arms and `remove`'s `kept` arm, alike but for what the branch answers), and keep a branch over a twig that came back unchanged (`List/set/itself` and `Vec/eq_of_list`, in three arms).
- **`Node/canonical`** (199 lines, 12 deep) writes each of its three mirrored pairs of arms twice: an empty node against a branch, a leaf against a branch, and a branch whose position is below the other's.
- **Steps written as locals.** `Tui/Input/decode` (162 lines, `curios-prelude-build/std/Tui/Input/decode.crs`) and `Tui`'s `running` (137, `curios-prelude-build/std/Tui.crs`) name their steps as local functions, closed over the bytes and over the session, its scope and its queue.
- **`Toml/build`'s `walk`** (133 lines, 11 deep, `curios-prelude-build/std/Toml/build.crs`) descends into a table or into an array's element and puts what comes back in its place in five arms, each forwarding a failure as `Result`'s `!` forwards one.
- **`Str/search/occurrence`** (87 lines, 10 deep, `curios-prelude-build/std/Str/search.crs`) proves where a found needle's two ends stand in place, sixty lines inside its walk.

## Settled

- A step is a top-level function, never a new local.
- The facts of a parting are one structure, `Wedging(t, k)`, holding `c`, `d` and the facts by name: what a leaf is wedged in beside `t` at, and why. `/std/Map/digits/Parting(a, b, found)` keeps its word, what an answer of `crit` says of two runs.
- `running`'s steps, lifted, each take what they read of the program, the session, its scope and its queue; its loop, `after` and `step`, is the body itself.

## Stages

2. **`Map`'s parting.** The structure, which `parted` carries and the wedge lemmas take; `Map/insert`'s `parted` arm a named lemma. Check: `Map`'s tests pass, and `programs/spines/spines.crs` at the `wasm` rung builds no structure in `/std/Map`'s functions it did not.
3. **`Map`'s descent.** The twig at the key's digit and its placement, a branch over a twig that stands where the old one did, and a branch over a twig that came back unchanged, each a lemma `insert` and `remove` take; each body's own steps named. Check: `Map`'s tests pass.
4. **`Node/canonical`.** Each mirrored pair a lemma taken both ways round. Check: `Map`'s tests pass.
5. **`Tui/Input/decode`.** Its steps top-level functions of the bytes. Check: `Tui`'s tests pass.
6. **`Tui`'s `running`.** Its steps top-level functions of what they read. Check: `Tui`'s tests pass.
7. **`Toml/build`'s `walk`.** A descent into a table and one into an array's element, each a named step, a failure forwarded by `!`. Check: `Toml`'s tests pass and `cargo xtask conformance` holds.
8. **`Str/search/occurrence`.** That a found needle's two ends are boundaries, a lemma the walk calls. Check: `Str`'s tests pass.

## Verification and retirement

Each stage is `/std`'s build and its module's tests, with what its check names read again. What a walk over text stopped testing at run time when `Str`'s decoder came to read a continuation byte's range off the text's validity is timed after the handoff, as the cost it could move. Retired when the last body is named: the rule stays [the prelude build's](../../../curios-prelude-build/README.md#a-body-names-its-steps).
