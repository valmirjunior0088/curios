# curios-package

What a Curios package is, and everything that reads one: the `curios.toml` manifest, the walk that decides which manifest governs an invocation, the resolver that turns a declared dependency into a module tree, and the cabinet the results are filed in. It sits beside the compiler boundary rather than under it — `curios-pipeline` folds its stages over whatever scope it is handed, and deciding that scope is a product's job. The four laws the crate enforces are stated below, where its comments cite them by number; the subsystem's invariants and refusal discipline belong to the crate rustdoc, and the command-line and manifest reference to [usage.md](../documentation/usage.md).

## Design

### A compiler version belongs to the package or its enumerating umbrella

**Decision.** The effective `compiler` version is mandatory, and it states the compiler the package is written for. A standalone package declares it; an umbrella declares it once and every enumerated member inherits it without a local override. The existing governance walk decides membership, so a directory beneath an umbrella is not enough. Each dependency resolves its own owner, and is held to its own version as the package that reaches it is. A bare SemVer version is the one compiler the package is written for, which the running compiler must be exactly; written after `>=` it is the oldest, and the running compiler must be that version or a later one. Either is compared by SemVer precedence and checked before compilation or cached execution; it downloads no toolchain. The field's syntax and diagnostics are [the manifest reference](../documentation/usage.md#the-manifest)'s.

**Rationale.** Missing metadata cannot say which compiler a package is written for, and a parser error inside source another compiler reads does not identify that mismatch. A package is checked by the compiler that built it and by no other: a later one may refuse it, or read it otherwise, and nothing in the package says which, so a bare version is the one known to hold. A package others pin is refused, stated that way, by every compiler but one, and owes a revision to each release; `>=` is its author's word that it is meant to outlive the compiler that built it, written where a reader of the manifest sees it and held to nothing they did not write. Membership already owns project-wide configuration, while a package outside that membership owns its own contract. Requiring the declaration at that owner gives every package one requirement and every refusal the manifest somebody can edit. The existing compiler identity still keys cached verdicts: a release version cannot identify a developing compiler's implementation.

**Rejected.** An optional field leaves the requirement unknown. A bare version read as a minimum admits every later compiler on the word of an author who ran none of them and wrote nothing to say so. An upper bound, a caret or a tilde says which later compilers refuse the package, which no author can have checked of a compiler not yet released. A dependency exempt from the check reads one field two ways, by where the package stands. A per-member override duplicates the umbrella's declaration. Inheriting from a consuming package gives a dependency a requirement its author never declared.

### The four laws

1. **Declaration decides; location does not.** Modules exist because a header declares `mod`, artifacts because the manifest declares them, members because the umbrella enumerates them — a file nothing names is inert, wherever it sits. The two exceptions are a package's own `lib.crs` and `exe.crs`, whose presence beside the manifest is their declaration, for the reason `layout.rs` states.
2. **Identity is declared exactly once, by its owner.** A package names itself, every consumer refers to it by that name, so two dependents on one package share it rather than compiling it twice, and the filesystem spells structure, never names; no identity meaningful only in the compilation that assigned it is ever stored.
3. **Membership organizes; dependency compiles.** The umbrella's tree decides where `.curios/` goes and what a marker may resolve to; only declared dependencies order compilation, and neither implies the other. Declared dependencies also bound it: a unit may name the prefixes its manifest declares and `/std`, and nothing else — a transitive dependency is in the fold, and writing its prefix is refused by name.
4. **A refusal fires early and names both parties.** Conflicts, collisions, cycles and missing obligations are diagnosed before elaboration, against the file somebody wrote, never surfaced as an unbound name or a conversion failure holding no span.

### A module answers its own package's declarations

**Decision.** A foreign provider's `answers` table, `[foreign.<handle>.answers]`, is keyed by declaration, each named from the package's own root, plain and relative as an executable's `path` is, beside the export that answers it; the qualified name is made of the key and the package's name where the manifest is read. A path written in full is refused there, and so is a declaration a second row answers: a row states one export a declaration by its table's shape, and the rows of one manifest are held apart where they are read. The claims travel with the library's unit, and the fold holds each to a `foreign` that unit declares, for a unit compiled or restored alike; a unit's stored record holds the claims it was compiled under, so a stored unit, and a program's stored payload, which compiles none, is taken only under the claims the manifest makes now. A package with no library has none to claim. A row no claim names is the host's to answer.

**Rationale.** Who may answer a row is its declarer's to say (law 2), and a claim spelled as a qualified name can name any row of the compilation: a dependency's manifest could answer another package's row, or one of the standard library's, with a module of its own. Spelled from the package's root, a claim on anything else cannot be written, so no later stage holds a claim to its claimant. Whether a claim names a declaration is asked of the rows the unit holds, the compilation's own answer, where a walk over the manifest would predict a qualified name from a source position.

**Rejected.** A table keyed by export, under which one module's two exports, or two rows, can claim one declaration, and what refuses them is a check where the modules are linked; a qualified path checked against the claimant's prefix, a check where a spelling suffices; ownership decided where modules are linked, after every unit is compiled and with no mount in hand; a claim on a program's own row, which is one program's private name and no declaration of the package — a program reaches a row its package's module answers through the library, as it reaches everything else of the package; the link name written on the declaration, which puts how a row is answered into the source that only names it.

### A pin is derived by one command, and checked everywhere else

**Decision.** `curios pin` is the one command that writes a manifest, and the one place a hash is derived from a delivery; every other reader accepts a delivery only against the hash its row states, whichever transport delivered it. Adding a row and re-pinning one are one act. `member` and `catalog` rows, which point at no location, are not the command's to write. What a pin delivered is filed in the cabinet under the digest it turns out to have, and a fetch is described — its size, its kind, its exports, and that nothing verified it — before its pin is written. `curate` and `pin` reach the network through programs already on the machine: `git` for a package, and `curl` or `wget` for a module. A `[foreign]` provider states a `hash` whether its module is carried or fetched.

**Rationale.**

- **Computing the hash is the pin's point**, so the command that derives one cannot check one; everywhere else there is a hash written down to check against.
- **A row that did not exist is one with nothing to keep**, so adding and re-pinning are one act. A marker names no location: there is nothing to deliver and no hash to derive, and a word in the manifest is less to type than a command.
- **Filing a delivery under its own digest is sound**, since the digest is computed from it: the entry holds bytes that hash to its name, every reader hashes what it takes out again, and the `curate` after a pin finds it rather than fetching it twice.
- **A re-pin is the one moment a hash stops being a check and becomes a claim**, so what arrived is described before anyone believes it.
- **Acceptance is by hash, so any transport may deliver the bytes**, a mirror no weaker than the origin, and the transport already installed is the right one.
- **A carried module only looks covered by the tree hash its consumer pinned.** It is when its package came from git, but the entry package is hashed against nothing and `path` and `member` dependencies are unpinned, which is where a locally built module lives.

**Rejected.** A separate `add`, a second spelling of the same act; writing `member` and `catalog` rows from the command line; a network client vendored into the compiler; a `hash` for fetched modules alone.

### `.curios/` goes where a manifest governs, and its cabinet nowhere it was not pointed

**Decision.** Everything generated lands in one `.curios/` beside the governing manifest, the umbrella's where one governs, so members share it: what a command emits, by target, beside the cabinet, which holds whole what is kept for reuse. `CURIOS_CABINET` names a directory to stand in for the cabinet, and has no default; the command line reads it and hands it to what opens a governing root, and no library reads the environment. A source's hash scheme is a directory of its own. What a project reaches, read off its manifests (`Reach`) — every package its root holds with the graph each folds, their executables and tests, and the trees and modules those graphs pin — is what its own cabinet keeps, the rest taken away as a filing command ends (`curios-verdict`'s `collect_project`); a named cabinet keeps whatever is filed into it.

**Rationale.** A toolchain that writes into a home directory nobody pointed it at does what the person who ran it did not ask for. What is kept for reuse is keyed by what it is and says nothing about which project asked, so one directory of it is shared, moved or cleared whole, and told from what a command emits by the tree rather than by a table, as Cargo keeps its intermediates in a `build-dir` apart from its `target-dir` and Zig keeps `.zig-cache` apart from `zig-out`. A variable read where the command line starts leaves every cabinet a library or a suite opens the one it was handed. A scheme of its own lets a successor stand beside `c1` rather than replace it.

**Rejected.** A default cache directory divined from the environment. The families kept for reuse side by side with what a command emits, which only the reference's table told apart. The variable read where a cabinet is opened, which made a suite's hermeticity the shell's.

### Invocations share `.curios/` without a lock

**Decision.** No invocation locks `.curios/` or its cabinet, and none waits for another. Every file one writes there, or wherever a command is told to write, takes its place whole: written beside it under a staging name and renamed in (`curios_common::write_whole`), so a reader holds the file it opened and a running program the executable it started from. Two invocations that need one unit both compile it, and the last to file it stands.

**Rationale.** An editor's language server checks a document while its user builds in a terminal, and a lock makes one wait on the other: rust-analyzer gives Cargo a target directory of its own for that reason ([rust-analyzer FAQ](https://rust-analyzer.github.io/book/faq.html)), and Lake took its build lock out, since an interrupted build left it stale and it held the editor behind the terminal ([`Lake.Util.Lock`](https://lean-lang.org/doc/api/Lake/Util/Lock.html)). A whole file renamed into place is what the cabinet's writes already are, and what Go's build does with a binary it moves into place, so a lock buys nothing a reader needs: the price is the work two invocations repeat, which a cabinet hit spares the next.

**Rejected.** A lock on the directory, Cargo's, which queues the editor behind the terminal and leaves a stale file to an interrupted run. A write in place, which a running executable refuses as a busy text file and a concurrent reader can read half written.

### A manifest is read strictly

**Decision.** A `curios.toml` declares a package or an umbrella, never both; a key the reader does not take is refused; a path naming a file of the package, an executable's or a foreign row's, is spelled plainly, relative to the manifest, with no `.`, `..` or leading `/`, where a dependency's names a directory outside it, relative to the manifest or absolute; and no `git` or `rev` begins with `-`.

**Rationale.** A package is a namespace for definitions and an umbrella one for packages, and an umbrella whose first member is a package is one directory away from it. A misspelled key refused is an error where one taken is a setting that silently did nothing. The checks that keep a file in one unit compare a path as written, so a path has one spelling. `curate` hands a `git` and a `rev` to `git` as positional arguments, which would read a leading `-` as an option.

**Rejected.** A manifest that is both, as Cargo's root package beside its `[workspace]` table is; an unknown key warned of, as Cargo warns of an unused manifest key, which a build that succeeds scrolls away.

### `new` starts a package whole

**Decision.** `curios new` writes the manifest, `lib.crs`, `exe.crs` and a `.gitignore` for `.curios/`, and no flag asks for fewer.

**Rationale.** A package may be a library alone or a program alone, which deleting either file says, but starting one is not the moment to be asked: a flag asking would be answerable only by someone who already knows what the two are.

**Rejected.** A flag that starts only the library, or only the program.

### A stored unit is reused whole, and an edited one is compiled over it

**Decision.** A unit is filed whole and reused whole. An edited unit is compiled over the unit the cabinet holds, by a build as by a question, keeping every declaration whose reads the edit did not move, through the `Cache` seam `curios-verdict` implements over this crate's cabinet ([A stored unit is a baseline for an item-level recompile](../documentation/design/compilation/a-stored-unit-is-a-baseline-for-an-item-level-recompile.md)); nothing here recognizes a declaration. A dependency's verdict is cached against the compiler that reached it and verified against the files it was compiled from, so it is certified once when stored ([Cached verdicts](../documentation/design/soundness/cached-verdicts.md)).

**Rejected.** Parallel per-item certification — a serial define-all phase, then one `Certifier` per item over a shared read-only environment, verdicts sorted by item index. It spends concurrency inside the trusted base, where parallel verdicts equal serial verdicts becomes a thing to prove, to speed a cost paid once per dependency; any parallelism would also be native-only, since `curios-js` compiles `curios-cert` to a target without threads. Narrowing what a compiler upgrade invalidates is sequential, outside the trusted base, and comes first. The bench's `stored_prelude_measurements` retakes what certifying a unit costs.

### One subsystem, one owner

**Decision.** The manifest, the walk that decides which manifest governs an invocation, the resolver and the cabinet are one crate: of the cabinet, where `.curios/` and the cabinet are, the paths of its families, the families the package fills itself, materialized sources and fetched modules, what a project reaches, and the compiler's identity. `curios-pipeline` never learns it exists: it folds its stages over whatever scope it is handed, and deciding that scope is a product's job, as supplying the syntax registry already is. `curios` is the product that decides it, over this crate; `curios-js` never touches it.

**Rationale.** The four are faces of a single question — what is in this compilation, and where did each part come from — so one crate answers it rather than four seams through the driver. `curios-js` reaching none of it is the constraint that keeps a resolver from quietly assuming a filesystem.

**Rejected.** The addresses a unit and a payload are filed under, which pair with the record `curios-verdict` verifies, their one reader, and nothing here reads.
