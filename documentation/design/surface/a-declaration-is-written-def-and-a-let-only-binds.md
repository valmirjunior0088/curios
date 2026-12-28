# A declaration is written `def`, and a `let` only binds

**Decision.** `def` declares a value or a function: `def limit: Nat = 10;`, `def twice(n: Nat) -> Nat => n + n;`. A `let` binds a pattern to a value: in a block, for what follows it there, the final term of a program among them, and in a guard, for its arm. The two are words of their own because they follow rules of their own.

| | `def` | `let` |
| --- | --- | --- |
| Stands | among a module's items | in a block, or in a guard |
| Its type | stated, by an annotation or as a function's parameters and result | stated where the author likes |
| Its name | in scope of its own body and of every other declaration's, and `pub` where it is written so | in scope of what follows it, or of its arm, and never of its own value |
| Binds | a name | any pattern that cannot fail, and in a guard one that can |
| A second of the same name | refused | stands from there on |
| A `!` in its value | refused: a value that sequences is a function | runs where the `let` stands, and none stands in a guard |
| Its value is computed | once, the first time it is read | where it stands |

`def` is reserved, so an item that begins with it is a declaration whatever breaks past the word: the mistake is told as the declaration's, and the declarations around it are read. A `let` where an item is due is refused with the word that declares. A group imports a value by the word that declares it, `use List/{def List}`, as it does a module by `mod`. A declaration's signature is a type of its own in the compiler's tree, and its type cannot be missing there. Curios/Core is written with the same two words; the rungs past it keep `let` for what they hold at module scope, which is one block in order.

**Rationale.**

- **One word for both is told apart by what a reader does not look for.** With `let` for a declaration too, a program's items end where the first `let` states no type, so leaving a type out turns every declaration below it into a binding of the final term, and the refusal stands at the first of them that is used too early; stating a type on a step of the final term turns it into a declaration, whose `!` is then refused. Neither report can say what was meant, since the text does not.
- **A word that opens one thing owns what breaks in it.** A `let` that failed as a declaration has to be read again as a binding before anything can be told, and what follows it may be a declaration or the same block's next statement: the doubt is carried into the report, into where reading resumes and into whether a text is a program or a module. `def` leaves none of that to carry.
- **A function is a value.** `def f: (Nat) -> Nat = g;` declares one as `def f(n: Nat) -> Nat => g(n);` does, so one word declares both.
- **The peers that part the two give each a word.** Lean declares by `def` and binds by `let`, and its book [describes the second as the first in a term](https://docs.lean-lang.org/functional_programming_in_lean/getting-to-know/conveniences.html). Rust refuses `let` outside a function, where `fn`, `const` and `static` declare. OCaml writes both with `let`, parted by `in`, and has the defect the other way round: [an `in` written by mistake turns a definition into an expression, and what follows it nests inside](https://discuss.ocaml.org/t/syntax-error-on-in/12297/5). Swift reads a script's top-level variables as [a hybrid of a local and a global](https://forums.swift.org/t/se-0343-concurrency-in-top-level-code/55477), and wrote its rules on concurrency around that.

**Rejected.**

- **`fn` for a function and `const` for a value**: two words for one thing, and a third choice for a function written as a value.
- **A mark on the final term instead**, a word before it or a braced block: it ends the doubt at a program's tail, and leaves one word for two sets of rules everywhere else.
- **Better reports alone**: which `let` was written is still learned from a refusal, and only where there is one. A name written twice, or read before it stands, is no refusal where the block's rule gives it a meaning.
- **`def` as a word only at an item's head**, as `test` is, two names in a row telling it from a term: a broken one falls through to the final term's reading, and the name it keeps free is no loss.
- **`let` read as a declaration still, with a warning**: two spellings of one thing, and the doubt kept for as long as the old one is read.
