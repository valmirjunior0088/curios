# curios-explicate

Curios explication: `explicate_module` makes a linked Curios/ANF program explicit as Curios/CPS, the one-way door from meaning to mechanism between `curios-anf` and `curios-cps`, as `curios-erase` is between Curios/Core and Curios/ANF. Every encoding decision erasure deferred is made here, once: the carrier each scalar rides, each family's encoding and each field's slot, a match's dispatch, the reads a peel makes, and the cells a recursive group is knotted through. The table is the crate rustdoc's.

## Design

### Explication is a crate of its own, and the crate is explication

**Decision.** Explication is `curios-explicate`'s root and its top-level modules, and no module repeats the crate's name. The crate reads a program through `curios-anf`'s public interface and writes `curios-cps`'s, and neither of the two depends on it. It qualifies every `curios_anf` and every `curios_cps` name, as `curios-erase` and `curios-emit` qualify both representations they translate between (`.claude/rules/rust.md`).

**Rationale.** A crate's dependencies are what its build is redone for. A representation that took the next one for its explication alone would carry it into everything that reads it: the program that makes the prelude links erasure, erasure links ANF, and an edit to a crate it links makes the prelude again ([An image is taken by the files it was made from](../curios-prelude-build/README.md#an-image-is-taken-by-the-files-it-was-made-from)), so an edit of the continuation optimizer would elaborate, certify and erase `/std` again for a door the prelude never runs. Between the two representations, the door depends on both and neither on it.

**Rejected.** Explication as a module of `curios-anf` (`into_cps`), which made every reader of ANF a reader of CPS. Explication inside `curios-pipeline`, which takes both already: its unit tests would join a whole-program test binary, and the driver would own a translation besides stringing the stages together. A module named `into_cps` inside the crate, which spells the disambiguation the crate's name already makes, as `curios-erase`'s README rejects `into_anf`.
