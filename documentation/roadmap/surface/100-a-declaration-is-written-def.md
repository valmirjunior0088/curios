# A declaration is written `def`, and a `let` binds in a block alone

One word, `let`, writes two things today: a declaration at the top level and a binding in a block. They follow different rules, and what tells them apart in a program is whether a type is stated, which a reader does not look for. So a program changes meaning, or is refused far from the cause, when a type is added to a `let` or left out of one. This work gives the declaration a word of its own, `def`, and leaves `let` to the block. Next step: a delivery.

## What is wrong today

Shown on 2026-12-28 by `curios run`, on `main`'s code at `adbca2c390`. Each program opens with a `use` of what it names.

**A type left out makes everything below it local.** This is refused, "binding names itself", at `sum`:

```text
let limit = 10;
let sum(n: Nat) -> Nat => match n | 0 => 0 | k + 1 => n + sum(k) end;
print(Nat/to_str(sum(limit)))
```

With `let limit: Nat = 10;` it prints `55`. Without the type, `limit` opens the program's final term, and `sum` is then a binding of that term, which may not call itself. By the same step a function that calls the one below it is told that "`b` is not in scope", with nothing said of why, and an `induct` or a `pub let` below such a line is refused as standing in a term.

**A type stated makes a step a declaration.** `let args = Proc/args()!;` at the head of the final term runs, and `let args: List(Bytes) = Proc/args()!;` in its place is refused, "`!` outside a function".

**The rules that part them**, each as [the reference](../../language.md) states it:

| | At the top level | In a block |
| --- | --- | --- |
| Is in scope | everywhere in its module, itself included | in what follows it |
| May call itself, or one written below it | yes | no |
| Written twice | refused | the later one stands |
| States its type | always | where the author likes |
| Binds | a name | any pattern that cannot fail |
| Holds a `!` in its value | no | yes |
| Is computed | once, the first time it is read | where it stands |

[Only a declaration recurses](../../design/surface/only-a-declaration-recurses.md) decided the second row. This gives that rule a word to be seen by.

## Context

- **The grammar.** `parse_program_item` (`curios-surface/src/module.rs`) reads a `let` as an item, and where that fails asks whether the text opens as a local one (`contested`, `curios-parse/src/parser.rs`), so that a broken `let` is not blamed on the wrong reading. `closing_broken` carries the doubt on to the program's report.
- **The editor grammar.** `let_item` in `editors/tree-sitter/curios/grammar.js` wins over `let_term` by a dynamic precedence, and two entries of `conflicts` hold a declaration's name and a pattern apart.
- **Imports.** `use List/{let List}` imports the value and not the module, by the declaration's word, as `{mod List}` does the module.
- **Curios/Core** writes its declarations and its blocks with `let` as well, and `parse_core_item` commits to a declaration at the word.
- **The texts**, counted on 2026-12-28 at `ab34831595`: 2,982 declarations at the margin of the files of `/std`, 115 under `programs/`, 137 in other `.crs` files, some 80 in the documents' code blocks, and, by a pattern, about 7,000 in the strings of Rust tests, over 309 files.
- **Both words are three letters.** No column, span or line width moves, so no layout changes, and no report but in the word.
- **The name.** `def` is a name in one text of the tree, a ticket of 2026-11-17 on the soundness board.

## What other languages do

- **Lean** declares by `def` and binds by `let`, and its book [describes the second as the first in a term](https://docs.lean-lang.org/functional_programming_in_lean/getting-to-know/conveniences.html). It has a local `let rec` too, which Curios rejects.
- **Rust** refuses `let` outside a function, where `fn`, `const` and `static` declare.
- **OCaml** writes both with `let`, parted by `in`, and has this defect the other way round: [an `in` written by mistake turns a definition into an expression, and what follows it nests inside](https://discuss.ocaml.org/t/syntax-error-on-in/12297/5).
- **Swift** reads a script's top-level variables as [a hybrid of a local and a global](https://forums.swift.org/t/se-0343-concurrency-in-top-level-code/55477), and its rules on concurrency had to be written around that.

## Decisions

- **One word declares a function and a value.** `def twice(n: Nat) -> Nat => n + n;` and `def limit: Nat = 10;`. A function is a value here, and `def f: (Nat) -> Nat = g;` is one, so two words would part what the language does not.
- **`def` is reserved.** A head that begins no term commits, so what broke a declaration is told as the declaration's, where the words that may be names, `concept`, `satisfy` and `test`, fall through to the term's reading ([its decision](../../../curios-surface/README.md#a-top-level-item-is-dispatched-on-its-head-and-a-reserved-head-commits)). It costs the name `def`.
- **A `def` states its type**, as a declaration does today. One that leaves it out is refused on its own line, and what stands below it is still read as declarations.
- **A `let` stands in a body alone**, a program's final term included, and may state its type there like any other, so `let args: List(Bytes) = Proc/args()!;` may open that term.
- **`use List/{def List}`** imports the value.
- **Curios/Core takes the word too**, a dump being written in the program's words.
- **`let` declares nothing from then on, and nothing reads the old form.** Where an item is due, the word is declined as any word that heads none is, and the refusal says that a declaration is written `def`.

## Stages

1. **`def` is read, and every text is written with it.** The word is reserved. The parser reads it wherever it read a `let` as a declaration, in both dialects and in a `use` group; the printer, the formatter and the documentation pages write it. The texts are rewritten at the places today's parser names as declarations, `item_spans` of `parse_for_format`, by a driver that does not land, so no local `let` is touched by a guess. A test's string it cannot read, one holding a mistake on purpose, is rewritten by hand and read. Through this stage alone, `let` declares as well, so that the driver can be checked. **Check**: each rewritten file differs from its old text in that word alone; `/std` compiles to the same declarations as before; the suites pass, no snapshot changed but in the word.
2. **`let` leaves the top level.** The old reading goes, with `parse_let_opening` and what `closing_broken` asks on its account; `contested` stays for its other use, a word that heads no item. The reports are restated: a type left out, a `!` in a declaration, a declaration below the final term, `let` where an item is due. **Check**: each program above as a test, the first refused at `limit` for its missing type and `sum` read as a declaration beside it; an annotated `let` opening the final term, accepted; a mistake in a `def`, told once and with the declarations after it still read.
3. **The editors follow.** Both tree-sitter grammars and Zed's queries; the dynamic precedence and the conflicts it answered go. **Check**: the grammars' own suites, and every `.crs` file of the tree read with no error.
4. **The documents say it.** `language.md`, with its section on top-level definitions; a decision in `design/surface/` holding the rule, its reasons and what was rejected; [A test is a declared description, and a proof is a `let`](../../design/tooling/a-test-is-a-declared-description-and-a-proof-is-a-let.md), renamed with its links; the crates' `README.md`s, `.claude/rules/` and `.claude/commands/` where they write one. **Check**: the links step, and no code block left with a `let` that declares.

The branch lands whole, at a time when no other branch is open, since it touches nearly every test file. A branch that must stand through it rewrites its own texts with the driver after its rebase.

## Rejected

- **`fn` for a function and `const` for a value**: two words for one thing, and a third choice for a function written as a value.
- **A mark on the final term instead**, a word before it or a braced block: it ends the doubt at a program's tail, and leaves one word for two sets of rules everywhere else.
- **Better reports alone**: the reader still learns which `let` was written from a refusal, and only where there is one. A name written twice, or read before it stands, is no refusal at all where the block's rule gives it a meaning.
- **`def` as a word only at an item's head**, as `test` is, two names in a row telling it from a term: a broken one would still fall through as a `let` does today, and the name it keeps free is no loss.

## Verification

The programs above, as tests; the suites of `curios-surface`, `curios-parse`, `curios-module`, `curios-elab`, `curios-pipeline`, `curios-document`, `curios-wonder` and `curios`; the editors' own; and `/std` compared declaration by declaration with what it was.

## Retirement

Retired with the last stage. The rule is then the new decision's, and the reference's; nothing here is kept.
