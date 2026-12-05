# Elaboration hands on no form lowering wrote

**Adopted.** Core's term and items hold what lowering writes for elaboration to read: forms of its own, states written inside Core's forms, metavariables and sorts it mints, a binder's written place and an item's island. So `curios-core`, a crate of the trusted base, defines them, every stage after elaboration answers for them, and the certifier judges terms some of whose fields it ignores. They leave Core: what lowering writes is a term of its own above `curios-core`, sharing Core's shapes, and Core is what elaboration hands on and nothing else. The user adopted it on 2026-12-02 for the trusted base it shrinks, and settled its direction, its reach and its design on 2026-12-05. [An independent certifier re-checks what the elaborator accepts](../../design/soundness/an-independent-certifier-re-checks-what-the-elaborator-accepts.md) states the tree until this replaces it.

**Its next step is delivery**, stage 3 first.

## What is wrong today

Lines and figures are at `abe55fba0`; a code line is one neither blank, comment-only nor in a test.

- **Lowering's own forms.** `Subterm::Transient` (`curios-core/src/term/subterm.rs`) holds the forms lowering writes and elaboration consumes: a match as written (`Matrix`, with its rows, guards and patterns, `curios-core/src/term/matrix.rs`, 209 code lines), an infix, a numeric literal, a `!`, an ascription, a derived witness body, a name before its instance is chosen and a method named by its path; and three written states, a projection by a label or a written position, a tuple with its labels and a structure literal with its entries and its spread (`curios-core/src/term/shape.rs`). `Stage::Core` and `Stage::CoreElab` (`curios-pipeline/src/stage.rs`) name the two phases as two rungs of one type.
- **Every stage after elaboration answers for them.** Zonk panics (`curios-elab/src/zonk.rs`), as erasure does twice (`curios-erase/src/eraser/typed.rs` and `eraser/walk.rs`); the certifier refuses them as `Error::NotCore` (`curios-cert/src/certifier/infer.rs` and `module.rs`); and four analyses of `curios-analysis/src/` answer as of a real node: `case_equation` answers no, positivity takes one as opaque, totality walks its subterms and variance its children. Totality's arm says its walk reads lowered terms; its callers, `curios-elab/src/elaborate/module.rs` and `curios-cert/src/recheck.rs`, hand it elaborated ones.
- **A row's function is an invariant its readers hold.** `Row` holds its body and each guard's term as a `Term` that lowering always makes a function. The match compiler unwraps it three times, "a row's body is a function over its binders" (`Compiler::body`, `labels` and `opened`, `curios-elab/src/elaborate/matrix.rs`), and asserts its binder count besides.
- **Metavariables and sorts lowering mints.** Lowering mints a metavariable for each `_` and `?` (`MetavarOrigin::Hole`, `MetavarOrigin::Goal`), a universe level for each written `Type` or `Prop` and a quality for each written `Sort` (`curios-module/src/into_core/context.rs`). It hands their counts and seeds beside the module (`Mints`, `curios-core/src/names.rs`): elaboration's minting, done by lowering.
- **A binder's written place and an item's island.** `Label::written` (`curios-core/src/scope.rs`) rides every Core binder, copied off the local's identity (`Mint`, `curios-core/src/names.rs`), and Curios/Core spells it `#{written = n}`. `Definition::island`, `Made::island`, `RecDefinition::island`, `InductDecl::module` and `StructDecl::module` are the state of the representation-privacy check elaboration stands at (`curios-elab/src/context/posture.rs`). Nothing after elaboration reads either.
- **Curios/Core text spells lowering's forms and reads the program's sugar.** `curios-surface/src/core_text/transient.rs` (565 code lines) writes each transient under a decorator in the program's spelling, `#{node = Infix} (a + b)`, and reads it back, so a `.crsc` hands the certifier a node it can only refuse, and `wonder --stage core` prints them. The dialect (`curios-surface/src/dialect.rs`) gates one way only: the program's sugar stays in Curios/Core's tree and grammar, and its reader refuses the sugar by hand where it stands bare (`Refusal::ProgramForm`, twelve sites in eight files of `curios-surface/src/core_text/`). `curios-surface/README.md`'s dialect decision rejects that shape for a print's forms, "which every reader would refuse by hand".

## What the design keeps

- **Elaboration elaborates Core.** It hands a metavariable's candidate back to itself to re-validate it (`check(context, &inverted, …)`, `curios-elab/src/convert.rs`), and a suggestion likewise (`curios-elab/src/suggest.rs`). It builds each derived witness's body and elaborates it (`curios-elab/src/derive.rs`), and takes a match it rebuilt back "through re-elaboration at its goal" (`curios-elab/src/elaborate/match_.rs`). Its arms for `InductType`, `Variant`, `StructType`, `Match` and `Instance`, which lowering never writes, serve only that. The comment on an infix's arguments (`curios-elab/src/elaborate/binding.rs`) names three more, erasure, zonk and archive restoration, none of which elaborates: zonk calls no elaboration, and `curios-erase` and `curios-prelude` link `curios-elab` in their tests alone.
- **Reports quote what was written.** `curios-elab/src/written.rs` folds elaborated Core back into lowering's forms, a slot into its label and an application into an operator or a method, for a report to print through `curios-surface/src/from_core.rs`.
- **Lowered modules are stored.** Elaboration reads the lowered module as Core's own `Definitions` (`elaborate_and_zonk_unit`, `curios-elab/src/elaborate/module.rs`). `PreparedText` (`curios-module/src/into_core.rs`) archives it, each item on its own; a later lowering over it and a witness's key read it (`lowered_item`, `lowered`, `written`).

## The direction

Core's shapes become generic over the term they hold. `Intrinsic<T = Term>` (`curios-core/src/intrinsic.rs`) already is, "everything that gives an intrinsic meaning … stated at `Term` alone", and `Scope<A, B: Bound = Term>` and `Telescope<B>` already are over what they bind. Core's term is a handle over `Subterm<Term>`, with no variant for anything lowering writes. The lowered term is a handle of its own, defined above `curios-core`, over a node that is either one of Core's shapes over lowered children or a written form:

```text
Term     = handle over Subterm<Term>
Lowered  = handle over Core(Subterm<Lowered>) | Written(Written<Lowered>)
```

Lowering writes the lowered term, elaboration reads it and builds Core, and Core enters it wherever elaboration elaborates Core. Every stage after elaboration loses its arms with nothing in their place. Each construct keeps one shape, shared by elaboration's input and its output. The certifier decision's Rejected paragraph turns down an IR where "every construct would have two representations" and "the translation into it would be trusted and unchecked", and this meets neither: elaboration builds the Core the certifier checks, as it does now. No type exists only to forbid a variant at a phase.

`Mints` already keeps lowering's seeds "beside the module, never on it", since "carried on the `Definitions` every stage shares, it would be a field each later one had to prove empty, and one the certifier could reach" (`curios-core/src/names.rs`). This states the same rule of the term and the items.

## Decided

- **The direction above**, chosen on 2026-12-05 over three others:
  - A phase parameter on Core's term, `Subterm<P>`, with a variant uninhabited at Core. It leaves a dead arm in every match on Core, which Rust asks for behind a reference, and a type whose only job is to forbid a use.
  - A lowered term of its own with every shape written again: two representations of every construct.
  - The program's tree as elaboration's input. Its input side, about 15,600 code lines, would be written again, and Core would still be elaborated through a second path.
- **What leaves Core:**
  - The eight transients.
  - The written states. A projection names a slot and nothing else; a tuple holds its fields; a structure literal holds its name, levels, parameters and fields. Their written forms are lowered ones, and a literal's spread is held apart from its entries, so it stands first by construction.
  - The holes, goals and written sorts. Elaboration mints them, one per written place, with their counts and seeds; every copy of one written `Type` still shares a level.
  - A binder's written place.
  - An item's island.
- **Where the lowered term lives.** `curios-surface` sits above `curios-core`, below `curios-module` and `curios-elab`, and outside the trusted base, since `curios-cert` takes it for its tests alone, behind `test-support`. The lowered term goes there, with `Mints` and `Minted` beside it, and no crate is added.
- **Core enters the lowered term by a walk that embeds it**, keeping the graph's sharing by a memo keyed by the held node, where re-validation and a suggestion hand Core back. Derivation and the rebuilt match build lowered terms directly. Turned down: a node holding a Core term whole, read by an elaborator generic over its input, which instantiates every rule of `curios-elab/src/elaborate/` twice.
- **Items are generic over the term too.** `Definitions`, `Items`, `Item`, `Definition`, `Made`, `RecItem`, `RecDefinition`, `InductDecl`, `StructDecl`, `ConceptDecl` and their parts default to `Term`. Lowering hands on `Definitions<Lowered>`, which `PreparedText` archives. Turned down: a lowered module of its own, a second set of item shapes.
- **What the lowered handle derives.** Its extent, and what a lowered term is asked for: its hash and archive, for `PreparedText` and a witness's key; its reach, for its scopes; its mentions, for the order of the items. `Bound` gains an associated node and label, `traverse` handing back the node.
- **One printer for the lowered term.** `written.rs` builds lowered terms for a report. `from_core` translates a lowered term to the program's tree. `wonder --stage core` prints the lowered module through it, in the program's spelling, which no reader reads back. Turned down: removing the rung.
- **A binder's written place rides the lowered scope's label.** Core's label, `Mint` and `Free` hold none, and the elaborator keeps the place of each binder it opens in its own scope (`curios-elab/src/context/scope.rs`). Turned down: a table beside the declaration, which nothing links to a closed binder but a label.
- **A dependency's islands are published beside its stored module**, as `Minted` is, for a later unit's elaborator (`curios-elab/src/context/in_scope.rs`). Turned down: re-deriving them from a name, which is flattened before.
- **`executed`** (`curios-pipeline/src/compile.rs`) stays in `curios-pipeline` and rewrites the lowered term.
- **A row's body and each guard's term are functions by their type.** `Row` and `Guard` hold `Func`, mapped by the matrix's walks as a function's telescope is, and the match compiler's three unwraps and its binder-count assertion go with nothing in their place. This is the third change of the root finding "The match compiler reads again what it already decided of a cell", chosen on 2026-12-02 and handed here on 2026-12-05.
- **Metavariables stay in Core**, as Lean's `Expr`, Agda's internal `Term`, Idris 2's `TT` and Rocq's `EConstr` hold theirs, and the certifier refuses one as it does now.
- **The dialect gates both ways.** Curios/Core text spells Core, and so no lowered form. The decorator spellings of the transients, the written states' spellings and `#{written = n}` go. The program's sugar is `Unwritable` in Curios/Core, with no production in its grammar, `editors/tree-sitter/curios-core/grammar.js` and the `.crsc` grammars included. `Refusal::ProgramForm` goes with nothing in its place, and `Subterm::Core`, which `Shown`'s forms share, is named for what it holds.

## Peers

Every peer's elaborator reads a type of its own and hands on a kernel term that holds metavariables and no sugar.

- **GHC** indexes its syntax tree by the pass (Najd and Peyton Jones, "Trees that Grow"), typing a constructor a pass cannot hold `DataConCantHappen` ([`GHC.Hs.Extension`](https://hackage.haskell.org/package/ghc-9.14.1/src/GHC/Hs/Extension.hs)). It desugars the typechecked tree into Core, a type apart ([`GHC.HsToCore.Expr`](https://hackage.haskell.org/package/ghc-9.10.1/docs/src/GHC.HsToCore.Expr.html)). Curios already adopts the idiom in `curios-surface`'s `Dialect`, and not on the kernel term, which GHC never indexes.
- **Dhall** indexes its one expression type by what an import is: `Expr Src Import` before resolution, `Expr Src Void` after ([`Dhall.Import`](https://hackage.haskell.org/package/dhall-1.42.2/docs/src/Dhall.Import.html)). That is the phase parameter on a core term, avoided for the arm every match keeps.
- **Idris 2** elaborates `RawImp` into `TT` ([implementation overview](https://idris2.readthedocs.io/en/latest/implementation/overview.html)), two types spelling the same binders, applications and holes. Its separation is adopted; its second set of shapes is avoided.
- **Agda** type-checks its abstract syntax into internal syntax, which holds `MetaV` ([core language](https://agda.readthedocs.io/en/latest/language/core-language.html)). It has no independent kernel.
- **Rocq** internalizes `constr_expr` into `glob_constr` and pretypes it into `EConstr` with evars ([`Constrintern`](https://ocaml.org/p/rocq-runtime/9.2.0/rocq-runtime.interp/Constrintern/index.html)), which its kernel refuses.
- **Lean 4** elaborates `Syntax` into `Expr`, postponing synthetic metavariables ([`Lean.Elab.SyntheticMVars`](https://lean-lang.org/doc/api/Lean/Elab/SyntheticMVars.html)). Its kernel refuses a declaration with metavariables ([Zulip](https://leanprover-community.github.io/archive/stream/270676-lean4/topic/synthetic.20vs.20non.20synthetic.20meta.20variables.html)).

None shares its kernel term's shapes with its elaborator's input. Curios can, because its shapes already take what they hold as a parameter, and must, because its elaborator elaborates its own output.

## Stages

3. **A row's body and guards are functions.** `Row` and `Guard` hold `Func`, reaching the lowering (`curios-module/src/into_core/lowerer/match_compile.rs`), Curios/Core text (`curios-surface/src/core_text/transient.rs`), `curios-surface/src/from_core.rs` and the pipeline's `executed`; the match compiler's three unwraps and its assertion go. Check: the suites of `curios-core`, `curios-module`, `curios-surface` and `curios-elab`, `curios`'s match rules, and no verdict moves.
4. **Elaboration mints the holes, goals and written sorts.** Lowering writes each as a transient with its place, and elaboration mints its metavariable, level or quality, one per written place, with the seeds `Mints` holds today. Check: `curios-module`'s and `curios-elab`'s suites pass, and no verdict moves.
5. **Core's shapes and items are generic over the term they hold**, with `Scope`, `Telescope` and `Bound`, and `Term` a handle over `Subterm<Term>`. `Bound` states a walk over the terms a binding form holds, so what `Telescope` writes once per body today, `any_metavar` four times and `any_term` twice (`curios-core/src/scope/telescope.rs`), is one implementation each. Check: no behaviour moves, and `/std`'s images are byte for byte.
6. **The lowered term.** `curios-surface` gains the lowered handle and its written forms, and `Mints` and `Minted` move beside them. Lowering writes `Definitions<Lowered>`, elaboration and derivation read it, re-validation and suggestions embed Core into it, reports and `wonder --stage core` print it, and `executed` rewrites it. `Transient` leaves `Subterm`, and with it every arm after elaboration and `NotCore`'s case for it. The written place leaves Core's labels and locals, and the island leaves Core's items. The comments of totality's arm and of the infix's arguments are corrected where they move.
7. **Curios/Core text spells Core.** The lowered forms' spellings and `#{written = n}` go, the program's sugar leaves Curios/Core's tree and grammars, and `Refusal::ProgramForm` goes.

## Verification and retirement

- No verdict moves and no executable changes: every ticket of the soundness board keeps its verdict, and `/std`'s verdicts and emitted modules are equal. `/std`'s images change only where a field this removes was stored or hashed.
- No stage after elaboration answers for a lowering-born form: zonk's, erasure's, the analyses' and the certifier's arms are gone, with nothing in their place.
- `curios-core` defines none of what leaves it, and the count of trusted lines removed is stated at a commit.
- Curios/Core text has no production for the program's sugar, and its reader refuses none of it by hand.
- Then this is deleted, its number left as a gap. The certifier decision's Rejected paragraph, `curios-core/README.md`, `curios-surface/README.md`'s mission and dialect decision with its `Cargo.toml` description, and `Stage`'s two rungs are restated, and the `Transient` doc goes with the type.
