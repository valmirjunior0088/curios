# A family's value is evaluated in what it names of the family

**Not refined yet.** [A top-level value is computed where its unit is compiled](../../design/compilation/a-top-level-value-is-computed-where-its-unit-is-compiled.md) holds a row as an import so that the values of a family do not cost its square, an evaluation paying for what its fragments name of the row. They cost it all the same: an item evaluated where its unit is erased is linked after every item it reaches, each whole, and a family's item holds a function for each of its constructors, which is held as no import. So a top-level value that applies one constructor links them all. How an evaluation takes of an item only what it names has no design. What follows is what the tree and a profile show, and no part of a design.

## What is wrong today

- A constructor is erased as a function of its family's item (`erase_item`, `curios-erase/src/eraser/unit.rs`), and an application of one calls it. `reached` (`curios-erase/src/link.rs`) takes the item binding each function a fragment imports, and `Linking::add_reached` links that item's fragment whole, so `evaluate` (`curios-erase/src/evaluated.rs`) writes a function for each constructor of a family into the module of every value that applies one.
- [A judgment does not pay its scope](../../design/compilation/every-stage-but-reduction-costs-the-graph-it-is-handed.md) is held by counts, and the evaluator reads no Curios/Core term: `growth_slopes`' record over `a041ffafd` (`xbench/records/growth_slopes/02.toml`) reads erasure's looks at 2.00 for `Values`, a family's constructors each bound to a value of its own, and bounds nothing else of it.

## Known

- At `20c074147`, evaluating a value of a family makes about seven allocations and takes about a thousand bytes for each constructor of the family, whatever the value names: 278,600 allocations and 40.8 MB over 200 values of 200 constructors, 1,031,800 and 160.1 MB over 200 values of 800, and 1,114,400 and 163.2 MB over 800 values of 200 (`evaluate_item` under `--profile`).
- Each such evaluation links one item, the family's (`evaluate::item::linked`), and folds one closed application (`evaluate::item::candidates`).

## What peers do

- [Lean 4](https://lean-lang.org/doc/api/Lean/Compiler/IR/Basic.html)'s intermediate representation holds a constructor's application as an expression of its own, `Expr.ctor`, and no call.
- GHC's worker is the constructor itself and its [wrapper](https://hackage.haskell.org/package/ghc-9.4.2/docs/src/GHC.Types.Id.Make.html) an ordinary top-level binding that calls it; where a wrapper was not inlined, constructions [became calls into it](https://gitlab.haskell.org/ghc/ghc/issues/16977).

## Open

- Whether erasure writes a constructor applied to all its fields as the construction, so that a value that only builds computes nothing and is not evaluated; and what that asks of a constructor whose signature drops a field, and of one applied short.
- Whether an evaluation links, of an item it reaches, the functions its fragments name with what those reach, where its record names forms whole (`Part::Forms`).
- Whether an evaluation can read a constructor's function as the optimizer's reconstruction reads one (`curios-anf/src/optimize/reconstruct/templates.rs`), a template of arguments to fields, without linking it.
- What holds it once it lands: erasure's allocations for `Values`, which nothing bounds.

## Verification and retirement

Stated once a design says what an evaluation links: `growth_slopes`' erasure allocations and bytes for `Values` are the figures to read, and the specification is retired with the decision's sentence on a row restated for a constructor.
