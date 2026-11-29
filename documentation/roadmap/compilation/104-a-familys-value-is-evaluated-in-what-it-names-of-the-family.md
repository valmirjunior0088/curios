# A family's value is evaluated in what it names of the family

[A top-level value is computed where its unit is compiled](../../design/compilation/a-top-level-value-is-computed-where-its-unit-is-compiled.md) holds a row as an import so that the values of a family do not cost its square, an evaluation paying for what its fragments name of the row. They cost it all the same: an item evaluated where its unit is erased is linked after every item it reaches, each whole, and a family's item holds a function for each of its constructors, which is held as no import. So a top-level value that applies one constructor links them all, and so does every program that names one.

## What is wrong today

- A constructor is erased as a function of its family's item (`erase_item`, `curios-erase/src/eraser/unit.rs`), and a use of one names that function: an application calls it, and a constructor passed bare is the function. `reached` (`curios-erase/src/link.rs`) takes the item binding each function a fragment imports, and `Linking::add_reached` links that item's fragment whole, so `evaluate` (`curios-erase/src/evaluated.rs`) writes a function for each constructor of a family into the module of every value that applies one.
- A program is linked the same way: one that names a constructor of `/std/Io/Error` holds a function for each of its fourteen, the ones it never names among them, until the optimizer drops them (`wonder --stage anf`).
- [A judgment does not pay its scope](../../design/compilation/every-stage-but-reduction-costs-the-graph-it-is-handed.md) is held by counts, and the evaluator reads no Curios/Core term: `growth_slopes`' record over `a041ffafd` (`xbench/records/growth_slopes/02.toml`) reads erasure's looks at 2.00 for `Values`, a family's constructors each bound to a value of its own, and bounds nothing else of it.

## Known

- At `20c074147`, evaluating a value of a family makes about seven allocations and takes about a thousand bytes for each constructor of the family, whatever the value names: 278,600 allocations and 40.8 MB over 200 values of 200 constructors, 1,031,800 and 160.1 MB over 200 values of 800, and 1,114,400 and 163.2 MB over 800 values of 200 (`evaluate_item` under `--profile`).
- Each such evaluation links one item, the family's (`evaluate::item::linked`), and folds one closed application (`evaluate::item::candidates`).
- A constructor is a name its family's item makes and holds in no definition, its value spelled from its case's signature (`curios_core::Made`), and the eraser reads one where it is named (`Eraser::constructor`, `curios-erase/src/eraser/walk.rs`), as it does to tell a proof's constructor.
- A structure's literal is erased as the construction it is, and its item holds its row and no function.

## Decided

A constructor is erased where it is named, as its value written there: an application of one to all its fields is the construction, and one named bare or applied short is a function written in place around it. A family's item then holds its rows and no function, as a structure's does, so nothing imports a function of it: an evaluation links nothing for a family, a value that only builds computes nothing, and a program holds no constructor it does not name.

- **Rejected: an evaluation linking, of an item it reaches, the functions its fragments name.** It splits every fragment by function for the one item that holds independent ones, a group's members reaching each other, and leaves a constructor a call until the optimizer rebuilds the construction.
- **Rejected: the evaluator reading a constructor's function as a template.** A second reading of what erasure already holds as the constructor's value, in the one consumer that pays.

## What peers do

- [Lean 4](https://lean-lang.org/doc/api/Lean/Compiler/IR/Basic.html)'s intermediate representation holds a constructor's application as an expression of its own, `Expr.ctor`, and no call.
- GHC's worker is the constructor itself and its [wrapper](https://hackage.haskell.org/package/ghc-9.4.2/docs/src/GHC.Types.Id.Make.html) an ordinary top-level binding that calls it; where a wrapper was not inlined, constructions [became calls into it](https://gitlab.haskell.org/ghc/ghc/issues/16977).

## Stages

1. **An application to all its fields is the construction.** Erasure writes the construction where a constructor is applied in full, its erased fields dropped as its signature drops them. Check: `growth_slopes` reads erasure's allocations and bytes for `Values` linear in the family, over 100, 200, 400 and 800 constructors, and `curios`' `tests::profile` holds a value of a family twice as wide evaluated in the same bytes.
2. **A constructor named bare or applied short is a function written in place, and the item holds none.** `erase_item` writes no function for a constructor, and the name is no binding of the item's erased form. Check: a program that passes one constructor of a family bare holds no function of another (`wonder --stage anf`), and the suites that pin a constructor's call hold the construction.

## Verification and retirement

`growth_slopes`' erasure allocations and bytes for `Values` are the figures to read. The specification is retired with the decision's sentence on a row restated for a constructor, and `curios-erase`'s README stating what a family's item holds.
