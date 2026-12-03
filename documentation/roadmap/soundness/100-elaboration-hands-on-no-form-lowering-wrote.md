# Elaboration hands on no form lowering wrote

**Adopted, and not refined yet.** Curios/Core's term holds the forms lowering writes for elaboration to read, past elaboration and into the trusted base. They leave it: `curios-core` defines none of them, no stage after elaboration has a node of theirs to answer for, and the certifier's input admits none. The user adopted it on 2026-12-02, for the trusted base it shrinks. How it is done is not settled, and no stage below is taken before its refinement. [An independent certifier re-checks what the elaborator accepts](../../design/soundness/an-independent-certifier-re-checks-what-the-elaborator-accepts.md) turns down a fresh, metavariable-free IR for the certifier, for reasons weighed below, and states the tree until this replaces it.

**Its next step is refinement**: a design for each point of *Open*, put to the user.

## What it answers

- **One term, two phases.** `Subterm` (`curios-core/src/term/subterm.rs`) holds, beside the forms both checkers judge, `Subterm::Transient`: eight forms lowering writes and elaboration consumes, a match as written (`Matrix`, with its rows, guards and patterns), an infix, a numeric literal, a `!`, an ascription, a derived witness body, a name before its instance is chosen and a method named by its path (`curios-core/src/term/shape.rs`). The pipeline names the two phases as two rungs of one type: `Stage::Core`, which carries them, and `Stage::CoreElab`, which carries none "by construction" (`curios-pipeline/src/stage.rs`), each item zonked strictly where it is published.
- **Every stage after elaboration answers for them.** At `2a6a17a32`, zonk panics ("transient node survived elaboration into zonk", `curios-elab/src/zonk.rs`), as erasure does twice (`curios-erase/src/eraser/typed.rs` and `eraser/walk.rs`); the certifier refuses them as `Error::NotCore` (`curios-cert/src/certifier/infer.rs` and `module.rs`); and four analyses answer as of a real node: `case_equation` answers no (`curios-analysis/src/case_equation.rs`), positivity takes it as opaque (`positivity.rs`), totality walks its subterms (`totality.rs`) and variance its children (`variance.rs`). The `Transient` doc defends one variant so that each stage dismisses the class with one arm; an answer a stage gives for a node that cannot reach it is the arm.
- **They are trusted code.** `curios-core` is one of the five crates that decide a judgment, and these forms are its code: `term/matrix.rs` whole, 209 lines of code at `2a6a17a32` without comments or blanks, the transient structures of `term/shape.rs`, the builders that make them, and their arms in `Subterm`'s walks, its archive and its hash.
- **Curios/Core text spells them, and so reads the program's sugar.** `curios-surface/src/core_text/transient.rs` (622 lines) writes each under a decorator in the program's spelling, `#{node = Infix} (a + b)`, and reads each back, so a `.crsc` may hand the certifier a node it can only refuse, and the lowered rung `wonder --stage core` prints them. Since Curios/Core text needs the program's sugar under a decorator, the dialect (`curios-surface/src/dialect.rs`) gates only one way: Curios/Core's own forms are no program's, while the program's sugar stays in the shared tree and grammar, and `core_read` refuses nine of its forms by hand where they stand bare (`curios-surface/src/core_text/read.rs`): a list literal, an operator, a `!`, a match with no head, a hole, a derived body, a string, a character and an intrinsic node a program plants. `curios-surface/README.md`'s dialect decision rejects the same shape for a print's forms, "which every reader would refuse by hand".

## The direction

The tree already holds the shape: `Dialect` (`curios-surface/src/dialect.rs`) writes one tree and one grammar for a program and for Curios/Core, each node once, a form only one of them writes an associated type the other sets to `Unwritable`, a type no value inhabits, so a tree of the other holds none and nothing matches one. Two readings ride it:

1. **The program's tree is what elaboration reads.** Lowering writes a tree of a dialect of its own, the program's tree with what lowering resolves stated in it, and elaboration reads that tree and builds Core. `Subterm` loses `Transient` outright, and `curios-core` defines no lowering-born form and gains nothing. Elaboration's input becomes a tree of another kind than its output, as Lean's, Agda's and Idris 2's elaborators read their surface syntax.
2. **The idiom on Core's term.** `Subterm` is generic over a phase, and the lowering-born forms are an associated type of it, which no value inhabits past elaboration. The forms leave the trusted base only where the lowering's phase is declared in a crate above `curios-core`, which keeps the parameter in every type it defines.

Reading 1 meets the goal whole, and reading 2 meets it with the parameter left in the trusted crate; the refinement weighs them by counts of what each moves.

**Under either reading, the dialect gates both ways.** Once Core holds no transient, Curios/Core text writes none, and the program's sugar is a form it does not write: each form of the shared tree is gated as Curios/Core's are, the program's sugar `Unwritable` in Curios/Core text with no production in its grammar. The nine refusals and the decorator spellings of the transients go with nothing in their place, and `Subterm::Core`, which `Shown`'s forms share, is named for what it holds. The README's dialect decision is restated with it: its rationale, that Curios/Core writes nearly every form a program does, rests on the transients this removes.

## Weighed against it

- **The certifier decision's Rejected paragraph.** A fresh, metavariable-free IR for the certifier is turned down because "the translation into it would be trusted and unchecked, and every construct would have two representations." Neither direction translates into anything the certifier reads: elaboration builds the Core it hands on, as it does now. Reading 1's lowered tree is the program's tree, written once for every dialect; reading 2's is Core's own, written once over a parameter. What is new is that the input elaboration reads and the output it builds are kinds apart, which the decision does not weigh.
- **The `Transient` doc's one arm a stage.** It is the cost this removes, not a reason against it: an arm for a node that cannot arrive is a panic, a refusal or an answer, and four of today's are answers.
- **Metavariables stay in Core.** They are the same question one phase later, and every peer below keeps them in the core term and has the kernel refuse them; whether Curios goes further is *Open*'s.

## Peers

- **GHC** parameterises its syntax tree by the compiler pass (Najd and Peyton Jones, "Trees that Grow", 2017): a constructor one pass cannot hold is given an uninhabited type, `DataConCantHappen`, and a match need not name it. Curios's `Dialect` is the same idiom.
- **Lean 4** elaborates `Syntax` into `Expr`: no sugar reaches `Expr`, which holds metavariables that the kernel refuses.
- **Agda** elaborates its abstract syntax into its internal `Term`, which holds metavariables; it has no independent kernel.
- **Idris 2** elaborates `TTImp` into `TT`, which holds metavariables.
- **Rocq**'s kernel term holds existential variables, which the kernel refuses; tactics and notations are outside it.

## Open

- **Which reading**, by the lines each moves out of `curios-core` and the trusted crates, the crates each reaches, and what elaboration's input becomes.
- **What lowering resolves, and where it is stated**: names, binders, a match's rows and the desugarings lowering does today (`curios-module/src/into_core`), each kept in lowering or moved into elaboration.
- **The lowered dialect**, under reading 1: a resolved name as a type of its own, where every dialect's name is a path today and Curios/Core text refuses a relative one at read; and the forms no parser writes, an intrinsic node the `/sys` roster plants, `Derive` and `Hole`, moved out of the program's dialect into the lowered one, so a program's tree holds only what a program writes.
- **How a subterm with no lowering-born form crosses**: rebuilt, by a walk that keeps the graph's sharing, or never needing to, where elaboration builds each node it hands on.
- **Archive, hash and the address-keyed memo** under reading 2's parameter, `curios_archive::archived(recursive)` among them.
- **Curios/Core text**: whether a `.crsc` still spells a lowered term, and in which dialect it is read where it does; `wonder --stage core`'s rung.
- **The pipeline's rewrite of a lowered program's tail** (`executed`, `curios-pipeline/src/compile.rs`), which reads a `!` and a match as written before elaboration.
- **Metavariables**: whether zonk hands on a term with none by its type, retiring the certifier's `NotCore` and erasure's other arm.

## Stages

Set at refinement, each put to the user before it is taken.

## Verification and retirement

- No verdict moves: `/std`'s images byte for byte, and every ticket of the soundness board keeps its verdict.
- No stage after elaboration answers for a lowering-born form: zonk's, erasure's, the analyses' and the certifier's arms are gone, with nothing in their place.
- `curios-core` defines none of the forms, and the count of trusted lines it removed is stated at a commit.
- Curios/Core text has no production for the program's sugar, and `core_read` refuses none of it.
- Then this is deleted, its number left as a gap; the certifier decision's Rejected paragraph, `curios-core/README.md` and `curios-surface/README.md`'s dialect decision are restated, and the `Transient` doc goes with the type.
