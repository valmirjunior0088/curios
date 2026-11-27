# A long body names its steps

The longest bodies of `/std` spell every step in place, nested ten deep and more, so none reads as what it does and a change to one step is a change inside all of it. Each names its steps as top-level functions, one body a stage.

## What is wrong today

- `Str/fold` and the walk `Str/leading` unroll one UTF-8 decoder, a lead byte's class, then each continuation byte's range, its bits shifted in and its proof carried: 119 and 161 lines nested 18 and 16 deep (`curios-prelude-build/std/Str.crs`).
- `Node/insert` is 332 lines (`curios-prelude-build/std/Map/internal/Node.crs`), and `Map/insert`'s `parted` arm builds its proof inline, an `Eq/subst` carrying `Node/wedged`'s thirteen arguments across `back`. The facts of where a key parts from a node (the position `c` the keys part at, the node's digit `d` there, `apart`, `past`, `at_d` and `small_d`) travel loose through `Inserted`'s `parted` (nine fields), `wedged` and `wedge_twigs` (thirteen arguments each) and `wedge_count` (ten).
- `Node/canonical` (198 lines), `Tui/Input/decode` (162), `Node/remove` (156), `Tui`'s `running` (136) and `Toml/build`'s `walk` (133) write each step in place, several nested ten deep or more.

## Settled

- A step is a top-level function, never a new local.
- A character is still read whole at its lead byte, as the comment above `Str/fold` argues.
- The facts of a parting are one structure, `Parting(t, k)`, holding `c`, `d` and the facts by name.

## Stages

1. **`Str`'s decoder.** The lead byte's class, a continuation byte read with its proof, and the character it builds, each a function `fold` and `leading` share. Check: `Str`'s tests pass, and `string_walk_ladder_measurements` reads a walk again.
2. **`Map`'s insertion.** `Parting(t, k)`, which `parted` carries and `wedged`, `wedge_twigs` and `wedge_count` take; `Node/insert`'s steps named; `Map/insert`'s `parted` arm a named lemma. Check: `Map`'s tests pass, and `spines_insert_slope` reads an insert again.
3. **`Node/canonical`.** Check: `Map`'s tests pass.
4. **`Tui/Input/decode`.** Check: `Tui`'s tests pass.
5. **`Node/remove`.** Check: `Map`'s tests pass.
6. **`Tui`'s `running`.** Check: `Tui`'s tests pass.
7. **`Toml/build`'s `walk`.** Check: `Toml`'s tests pass and `cargo xtask conformance` holds.

## Verification and retirement

Each stage is `/std`'s build and its module's tests, with the cost a named step could move read again where its stage names a measurement. Retired when the last body is named: the library is what states it.
