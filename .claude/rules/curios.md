---
paths:
  - "curios-prelude-build/std/**/*.crs"
  - "programs/**/*.crs"
  - "editors/**/*.crs"
  - "xboard/**/*.crs"
  - "xtask/tasks/**/*.crs"
  - "curios-pipeline/src/**/*.crs"
---

# Writing Curios

- Read `documentation/language.md` in full before writing or editing a `.crs` file. `curios-prelude-build/std/` is the reference for idiom and for a standard-library signature.
- Syntax forms are closed: a type opts into an operator or `!` with a `satisfy` witness against the form's `/std` concept, never with syntax of its own. A syntax proposal leads with what is impossible today, not with a shorter spelling of what already works.
- A `/std` module joins the library only through a `mod` line in its parent's header — `lib.crs` for a top-level module, the parent module's own file for a submodule. `curios-surface/src/registry.rs` changes only when Rust emits the new name.
- A module housing a type it re-exports is uppercase (`State`, `List/Sized`); a namespace of functions is lowercase (`Json/encode`, `ops`). No cryptic abbreviations: a name is spelled out, but where the field already spells one way — `cwd`, `stat`, `lstat` — that spelling is kept.
- A monad-shaped `/std` type is nominal — a type of its own, with its own `Monad` witness, and a `Lift` witness from each type whose actions its programs run — never an alias.
- An operation a standard names that an existing function already computes keeps the existing name, with the correspondence in its doc; no second spelling.
- Where a proof needs a trivial case, a relation that holds everywhere or a bound always met, `/std` states a lemma taking the proof, the literal written at the use, not a constant standing for the case.
- A refusal by the checker asks for a fact, never for a value. `n % 256`, `Nat/min(n, …)`, `Option/unwrap_or(x, 0)`, `none() => ""`, padding and an `exit(70)` arm all compile, and every test passes over them. Write instead the bound in the type the value comes from, even where that type is another module's; a proof taken as an argument; the arm refuted; or the `Option` handed back. The few defaults that stand, each documented where it is, are the ones [the standard library's decision](../../curios-prelude-build/README.md#std-invents-no-value-where-a-proof-belongs-takes-none-a-type-could-refuse-and-text-is-addressed-by-position) allows. A comment explaining why a value does no harm is the sign that it was made up.
- `/std` writes a type bare, imported by its name, but for one that lives in `Io`, which is written through it, `Io/Try(Io/Error, A)`, since the short name does not say that it performs input and output, and for a `Sized`, written `List/Sized`, `Bytes/Sized` or `View/Sized`, since it does not say of what; and a function of a type's module through that module — `Bool/holds(b)`, `Map/insert(m, k, v)`, `Io/scope(body)` — since the module names what the function is about, so a function that shares its type's word, `holds` beside `Holds`, never stands bare beside it; a function of a namespace is imported by its name, the namespace being a facade. The files of `/std/Io` import one another's types bare, `Error`, `Latch` and `Try`, as those of `/std/Tui` and `/std/http` do, and write through `Io` what `Io.crs` itself declares for a program, `Io/Scope` and `Io/Read`. So the decided-proposition vocabulary is written bare, `Holds(b)`, `True/qed()` and `False`, each file importing what it uses, `use /std/Bool/{True, False, Holds}`, as a program does and `documentation/language.md` teaches. The elaborator's door is `/std`'s own `prove`, imported loose as `print` is and written `prove()`, its proposition pinned by the expectation or given: `prove(@False)` is the contradiction an arm the facts rule out matches on. A spelling that is itself the subject, as a test of resolution through a facade, keeps what it tests.
- `{}` is the unit type and `()` the unit value; a name's visibility is independent of its representation's.
- An effect or a parser of `/std` that takes no argument is a function of none, called `now()`, `args()`, `Parse/str/char()`; a value spelled among functions of none leaves a caller to learn which each is, and whether a body sequences with `!` is the author's to change without moving a caller.
