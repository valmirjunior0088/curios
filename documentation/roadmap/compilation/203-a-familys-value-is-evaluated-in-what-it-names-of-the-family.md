# A family's value is evaluated in what it names of the family

[A top-level value is computed where its unit is compiled](../../design/compilation/a-top-level-value-is-computed-where-its-unit-is-compiled.md) holds a row as an import so that the values of a family do not cost its square, an evaluation paying for what its fragments name of the row. They cost it all the same: an item evaluated where its unit is erased is linked after every item it reaches, each whole, and a family's item holds a function for each of its constructors, which is held as no import. So a top-level value that applies one constructor links them all, and so does every program that names one. Beneath it is one value with two spellings: a written application is elaborated to a call of the constructor's name, where an arm's case equation and a reduct hold the value itself, and erasure makes a function of the name.

**Its next step is a delivery, stage 1**, once [a report spells no type by a word that is a local's](../surface/000-findings.md) has landed: two definitions of `/std/http/Framing` name a `length` beside a local of that word once the value is written out, and the library's printed text does not read back until then.

## What is wrong today

- A constructor is erased as a function of its family's item (`erase_item`, `curios-erase/src/eraser/unit.rs`), and a use of one names that function: an application calls it, and a constructor passed bare is the function. `reached` (`curios-erase/src/link.rs`) takes the item binding each function a fragment imports, and `Linking::add_reached` links that item's fragment whole, so `evaluate` (`curios-erase/src/evaluated.rs`) writes a function for each constructor of a family into the module of every value that applies one.
- Where `pile(rest, Stack/plate(stack))` grows a `Stack` in a loop, `wonder --stage anf-optm` still holds a function `/Stack/plate` whose body is the construction, and calls it at each step; `--stage cps-optm` holds no such function and builds the value where it stands. The program that runs pays nothing for it. Every pass between does, the closed evaluator and the pass that specializes a function to a literal it is handed reading a construction and meeting a call.
- A program is linked the same way: one that names a constructor of `/std/Io/Error` holds a function for each of its fourteen, the ones it never names among them, until the optimizer drops them (`wonder --stage anf`).
- [A judgment does not pay its scope](../../design/compilation/every-stage-but-reduction-costs-the-graph-it-is-handed.md) is held by counts, and the evaluator reads no Curios/Core term: `growth_slopes`' record over `a041ffafd` (`xbench/records/growth_slopes/02.toml`) reads erasure's looks at 2.00 for `Values`, a family's constructors each bound to a value of its own, and bounds nothing else of it.

## Known

- At `20c074147`, evaluating a value of a family makes about seven allocations and takes about a thousand bytes for each constructor of the family, whatever the value names: 278,600 allocations and 40.8 MB over 200 values of 200 constructors, 1,031,800 and 160.1 MB over 200 values of 800, and 1,114,400 and 163.2 MB over 800 values of 200 (`evaluate_item` under `--profile`).
- Each such evaluation links one item, the family's (`evaluate::item::linked`), and folds one closed application (`evaluate::item::candidates`).
- A constructor is a name its family's item makes and holds in no definition, its value spelled from its case's signature (`curios_core::Made`), and the eraser reads one where it is named (`Eraser::constructor`, `curios-erase/src/eraser/walk.rs`), as it does to tell a proof's constructor.
- A structure's literal is erased as the construction it is, and its item holds its row and no function.
- **Stage 1 was built as a prototype over `b4bff6cdd`**, `erase_item` left as it is. `/sys` and `/std` build and certify whole under it. No value that only builds is evaluated, and 200 values that compute over a constructor take 3.5 MB in `evaluate_item` at a family of 200 constructors and at one of 800, where they took 47.0 and 181.0; elaborating the library allocates 5.5% fewer bytes, certifying it 0.5% fewer, and `check` over `/std` takes no measurably different time.
- Under the prototype the pass that specializes a function to a literal (`curios-anf/src/optimize/evaluate/spine.rs`) meets constructions where it met calls. It copies a function again only for a literal already met or of fewer parts, which the pass's own sentence claims and nothing holds: a growing literal otherwise takes all 64 copies, and nine tests of `/std/Fmt` fail.
- Every test of the suites was run on the prototype, and six ask for something. Three state the old spelling and take the new one (`a_solution_holding_a_call_of_a_recursive_function_names_the_function`, `a_solution_met_against_a_projection_off_a_local_definition_is_that_projection`, `every_context_places_its_hole_under_the_former_it_names`); `a_nominal_type_and_a_constructor_are_written_with_their_marks` and `the_fifteenth_part_of_the_library_reads_back` are the open point below and the entry stage 1 waits for; and the profile's test of a family twice as wide reads no evaluation at all, so it needs a value that still computes.

## Decided

A constructor's name is elaborated as the value it stands for (decided by the user on 2026-12-15): its η-form, `curios_core::Made::constructor`'s body at the occurrence's levels, and that form applied to all its arguments is built as the construction wherever a term is made, beside `former_eta` in `built` (`curios-core/src/term/former.rs`), as [a type former applied in full is its node](../../design/theory/a-type-former-applied-in-full-is-its-node.md) has it of a family. One value then has one spelling in every stage that reads it. A family's item holds its rows and no function, as a structure's does, so nothing imports a function of it: an evaluation links nothing for a family, a value that only builds computes nothing, and a program holds no constructor it does not name.

- **Rejected: erasure alone writing the construction.** It reaches the same end for what is linked, and leaves the two spellings standing in Curios/Core, where elaboration and the certifier go on reading both.
- **Rejected: an evaluation linking, of an item it reaches, the functions its fragments name.** It splits every fragment by function for the one item that holds independent ones, a group's members reaching each other, and leaves a constructor a call until the optimizer rebuilds the construction.
- **Rejected: the evaluator reading a constructor's function as a template.** A second reading of what erasure already holds as the constructor's value, in the one consumer that pays.

## What peers do

- [Lean 4](https://lean-lang.org/doc/api/Lean/Compiler/IR/Basic.html)'s intermediate representation holds a constructor's application as an expression of its own, `Expr.ctor`, and no call.
- GHC's worker is the constructor itself and its [wrapper](https://hackage.haskell.org/package/ghc-9.4.2/docs/src/GHC.Types.Id.Make.html) an ordinary top-level binding that calls it; where a wrapper was not inlined, constructions [became calls into it](https://gitlab.haskell.org/ghc/ghc/issues/16977).

## Stages

1. **A constructor's name is its value in Curios/Core.** The elaborator writes the η-form, and the form applied in full is the construction wherever a term is made. The specialization pass holds its own sentence, a copy made again only for a literal already met or of fewer parts, in the same commit. Check: no constructor's name stands in a term of the prelude, beside `no_term_of_the_prelude_names_a_type_former`; a value of a family four times as wide is evaluated in the same bytes; a function handed a growing literal is copied no more than it is today; and the tests above take the new spelling, each named with its reason.
2. **A family's item holds its rows and no function.** `erase_item` writes no function for a constructor, nothing naming one. Check: `wonder --stage anf` of a program passing one constructor bare holds no function of another, and the suites that pin a constructor's call hold the construction.

## Open

- **What a reader of `wonder --stage text` loses.** The construction holds no parameter of its family, so `Option/some(@Nat, 3)` is written `Option/some(3)`, and fourteen of the library's fifteen parts read back without the mark. Settled in stage 1, by whether any text the compiler writes fails to read back for want of it: where none does, the test that pins the mark is restated.

## Verification and retirement

`growth_slopes`' erasure allocations and bytes for `Values` are the figures to read. The specification is retired with the decision's sentence on a row restated for a constructor, and `curios-erase`'s README stating what a family's item holds.
