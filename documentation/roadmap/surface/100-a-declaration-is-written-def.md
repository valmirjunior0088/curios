# A declaration is written `def`, and a `let` only binds

One word, `let`, writes two things today: a declaration at the top level and a binding in a block. They follow different rules, and what tells them apart in a program is whether a type is stated, which a reader does not look for. So a program changes meaning, or is refused far from the cause, when a type is added to a `let` or left out of one. This work gives the declaration a word of its own, `def`, and leaves `let` one meaning: it binds a pattern to a value, in a block for what follows it, and in an arm's guard for that arm. What the compiler holds to tell the two apart goes with the need for it. Next step: a delivery.

## What is wrong today

Shown on 2026-12-28 by `curios run`, with the compiler of `2bd75942a5`. Each program opens with a `use` of what it names.

**A type left out makes everything below it local.** This is refused, "binding names itself", at `sum`:

```text
let limit = 10;
let sum(n: Nat) -> Nat => match n | 0 => 0 | k + 1 => n + sum(k) end;
print(Nat/to_str(sum(limit)))
```

With `let limit: Nat = 10;` it prints `55`. Without the type, `limit` opens the program's final term, and `sum` is then a binding of that term, which may not call itself. By the same step a function that calls the one below it is told that "`b` is not in scope", with nothing said of why, and an `induct` or a `pub let` below such a line is refused as standing in a term.

**A type stated makes a step a declaration.** `let args = Proc/args()!;` at the head of the final term runs, and `let args: List(Bytes) = Proc/args()!;` in its place is refused, "`!` outside a function".

**A name written twice** is refused where its `let`s state a type, and the later one stands where they do not.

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

**The compiler holds machinery only to tell the two apart:**

- *The parser* (`curios-surface`, `curios-parse`). A `let` is read as an item, and where that fails its opening is read again as a local one (`parse_let_opening`, `contested`). The doubt is carried on in the error (`Commitment::Contested`, `is_contested`), and asked by `recover`, by the program's report (`closing_broken`) and by what form a text takes (`Form::of`). An item commits piece by piece, after its type, its parameters or its body (`owns_body`), in place of at its word.
- *Recovery* (`resume.rs`). A `let` past a `;` may be the next item or the body's own, so it is no place to resume at, and what it may have declared is guessed.
- *The tree.* One `LetSignature` serves both, so a declaration may stand in it with no type or as a lambda, which no declaration is. Each reader answers for that: an empty text on a documentation page (`print_let_head`), a hole in the lowering, a `top` flag in the printer.
- *The editors.* A dynamic precedence, and two entries of `conflicts`.

## Context

- **The texts**, counted on 2026-12-28 at `2bd75942a5` by a driver over the parser: 3,444 places in `.crs` files, 174 in `.crsc`, 92 in the documents' code blocks and some 200 in their inline code, some 60 in the browser tests' JavaScript, and some 11,600 in the strings of Rust tests. Of these, 2,600 stand in texts no parse reads, for a mistake or a placeholder, and are told by where the word stands among items and blocks.
- **Both words are three letters.** No column, span or line width moves, so no layout changes, and no report but in the word.
- **Imports.** `use List/{let List}` imports the value and not the module, by the declaration's word, as `{mod List}` does the module.
- **Curios/Core** writes its declarations and its blocks with `let` as well, and `parse_core_item` commits to a declaration at the word.
- **The documentation pages** take a declaration's word at one place, `keyword` (`curios-document/src/pages/context.rs`), and its signature from the shared printer (`print_let_head`), through `curios-module/src/into_core/document.rs`.
- **The name.** `def` is a name in one text of the tree, a ticket of 2026-11-17 on the soundness board.

## What other languages do

- **Lean** declares by `def` and binds by `let`, and its book [describes the second as the first in a term](https://docs.lean-lang.org/functional_programming_in_lean/getting-to-know/conveniences.html). It has a local `let rec` too, which Curios rejects.
- **Rust** refuses `let` outside a function, where `fn`, `const` and `static` declare.
- **OCaml** writes both with `let`, parted by `in`, and has this defect the other way round: [an `in` written by mistake turns a definition into an expression, and what follows it nests inside](https://discuss.ocaml.org/t/syntax-error-on-in/12297/5).
- **Swift** reads a script's top-level variables as [a hybrid of a local and a global](https://forums.swift.org/t/se-0343-concurrency-in-top-level-code/55477), and its rules on concurrency had to be written around that.

## Decisions

- **A `def` declares, and a `let` binds.** `def twice(n: Nat) -> Nat => n + n;` and `def limit: Nat = 10;`. A function is a value here, and `def f: (Nat) -> Nat = g;` is one, so two words for the two would part what the language does not.
- **`def` is reserved, and commits at the word.** A head that begins no term commits, so what broke a declaration is told as the declaration's, and the declarations after it are read, where the words that may be names, `concept`, `satisfy` and `test`, fall through to the term's reading ([its decision](../../../curios-surface/README.md#a-top-level-item-is-dispatched-on-its-head-and-a-reserved-head-commits)). It costs the name `def`.
- **A `def` states its type, and the tree holds it.** A declaration's signature is a type of its own, in which the type cannot be missing. One written without it is refused on its own line, and what stands below it is still read as declarations.
- **A `let` binds a pattern to a value**, in a block, a program's final term included, or in a guard. In a block it states a type where the author likes, so `let args: List(Bytes) = Proc/args()!;` may open the final term.
- **`use List/{def List}`** imports the value.
- **Curios/Core takes the word too**, a dump being written in the program's words. The rungs past it keep `let`: what they hold at module scope is one ordered block, whose recursions `let rec` spells out.
- **`let` declares nothing from then on, and nothing reads the old form.** Where an item is due, the word is declined as any word that heads none is, and the refusal says that a declaration is written `def`.
- **A `let` at the margin still ends a broken item's text**, since it opens a program's final term.
- **A program with a broken item is read on past it whatever broke.** A word that heads no item costs that item alone, as any other mistake does.
- **An archived ticket keeps its text**, as [the board](../../../xboard/README.md#a-ticket-whose-construct-left-the-language-is-archived) decides.

## Stages

1. **`def` is read, and every text is written with it.** The word is reserved, and read wherever a `let` declares, in both dialects and in a `use` group. The printer, the formatter and the documentation pages write it. The four editor grammars and Zed's queries read it in `let`'s place. A driver that does not land rewrites the texts. The compiler's own names for a declaration follow the word. Through this stage alone, `let` declares as well, so that the driver reads a text written in either. **Check**: every text of the tree, read by the parser before and after, gives the same tree or the same refusal but for the word; each program under `programs/` compiles to the same bytes; the board answers as before; the grammars' own suites pass, and every `.crs` file reads with no error.
2. **`let` leaves the top level, with all that told it apart**: everything listed under *What is wrong today*. The reports are restated. A local lambda's result, which no program can write, goes from the tree with `parse_let_opening`, its last question. **Check**: each program above as a test, the first refused at `limit` for its missing type with `sum` still read; an annotated `let` opening the final term, accepted; a mistake in a `def` told once, with what follows it read, on its own line too; a misspelt head told once, with nothing told of the names it may have declared; the comparison of stage 1 again, each difference named.
3. **The documents say it.** `language.md`; a decision in `design/surface/` holding the rule, its reasons and what was rejected; [A test is a declared description, and a proof is a `let`](../../design/tooling/a-test-is-a-declared-description-and-a-proof-is-a-let.md), renamed with its links; the crates' `README.md`s, `.claude/`, the roadmap and the comments of the code, where they write one. **Check**: the links step; no code block or inline snippet left with a `let` that declares.

The branch lands whole. A branch that stands through it rewrites its own texts with the driver after its rebase.

## Rejected

- **`fn` for a function and `const` for a value**: two words for one thing, and a third choice for a function written as a value.
- **A mark on the final term instead**, a word before it or a braced block: it ends the doubt at a program's tail, and leaves one word for two sets of rules everywhere else.
- **Better reports alone**: the reader still learns which `let` was written from a refusal, and only where there is one. A name written twice, or read before it stands, is no refusal at all where the block's rule gives it a meaning.
- **`def` as a word only at an item's head**, as `test` is, two names in a row telling it from a term: a broken one would still fall through as a `let` does today, and the name it keeps free is no loss.
- **`contested` kept for a word that heads no item**: it refuses such a program with that mistake alone, since the statements after it could read as definitions. They cannot any more.

## Verification

The programs above, as tests; the comparison of every text; the whole test suite, the editors' own, the browser bundle's and the distribution's, once, at the landing.

## Retirement

Retired with the last stage. The rule is then the new decision's, and the reference's; nothing here is kept.
