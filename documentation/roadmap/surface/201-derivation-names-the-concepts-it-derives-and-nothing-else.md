# Derivation names the concepts it derives, and nothing else

**Not refined yet.** A derived witness's body applies 8 functions and 11 theorems of `/std` that `SyntaxRegistry` names by path, so each is the compiler's as much as the library's: its signature is read by `curios-elab/src/derive.rs`, and a change to it in `/std` is a change to the compiler. The compiler names interfaces and never implementations — a concept's field reached by witness, the logic, or the type a literal denotes — as [Syntax forms are closed, semantics extend by witness](../../design/surface/syntax-forms-are-closed-semantics-extend-by-witness.md) has it of the prover's laws, and the user bound derivation by the same rule on 2026-12-10. It waits on a design no one has drawn: what a derived body is written from once it names none of them.

## What is wrong today

`DerivationSyntax` (`curios-common/src/syntax.rs`, filled by `curios-module/src/registry.rs`) holds, beside the fields of the concepts derived and `Ordering`'s constructors:

- **Eight functions**: `Spell/call`, `Spell/record` and `Spell/hidden`, which render a constructor over its payloads, a struct's fields and a hidden member; `Ordering/is_lt` and `Ordering/is_le`, which read `<` and `<=` off an `ord`; `Ord/by_tag/by_tag`, which orders two constructors by their place; and `Nat/hash/hash` and `Hash/delimited/delimited`, which hash a constructor's place and close a payload's run.
- **Eleven theorems**: `Ord/chains`; `Ordering/then/flips`, `first` and `second`; `Ordering/chains/then` and `le`; `Ord/by_tag/flips`, `chains` and `tied`; and `Hash/Key/then` and `last`, by which a derived `Ord/Lawful` and `Hash/Key` step their proofs a payload at a time.

No program meets a cost of it; what it costs is the compiler's hold on the library's own combinators.

## What is known

- **They are no law of an operator.** Each is a lemma or a combinator of `Ordering/then`, `Ord/by_tag`, `Hash/Key` or `Spell`, so no structure concept of `/std/ops` holds one, and inlining a proof at each derivation writes it again a payload at a time: `Ordering/chains/then` alone is a case analysis over two answers.
- **Some are the library's own form, and some only the compiler calls.** Generated code writes the form the library already writes, and no name of `/std` stands for something only the compiler calls, the rule [An arm is handed the index equations no variable solves](../arithmetic/105-an-arm-is-handed-the-index-equations-no-variable-solves.md) holds a family's no-confusion to. The tuples' witnesses in `curios-prelude-build/std/tuple.crs` are written with `Ordering/then`, `Ordering/chains`, `Hash/delimited` and `Hash/Key/then`, so there the form the library writes is what the registry names. `Ord/by_tag` and `Spell`'s `call` and `record` are applied nowhere in `/std`, its tests or the corpus outside their own modules.
- **A witness at the type's shape names concept fields alone.** A constructor's payloads compared as nested pairs, and a type's constructors as a sum, reach `Ord`'s and `Ord/Lawful`'s fields at the shape by resolution, the laws being the shape's witness carried across the correspondence. [One witness covers every tuple](200-one-witness-covers-every-tuple.md) derives a witness at every tuple shape, and [A witness spreads a base dictionary its members override](301-a-witness-spreads-a-base-dictionary-its-members-override.md) is the door a library's derivation enters by.

## Refinement

- What a derived body is written from: the witness at the type's shape, a concept whose fields are the combinators, or the registry keeping the combinators under a stated reason, each weighed on `derive.rs` as it stands and on what the emitted program becomes.
- What `Spell` is written from, whose rendering is the language's own syntax for a constructor's application and a struct's literal.
- Which of the eight functions is an interface by another reading: `Ordering/is_lt` and `is_le` are what `Ord/Lawful`'s own fields state `<` and `<=` by.

It retires when `DerivationSyntax` holds concept fields and constructors alone, every derived witness of `/std`, its tests and the corpus checks, and [A witness body may be written by the compiler](../../design/surface/a-witness-body-may-be-written-by-the-compiler.md) is restated for what a derived body names.
