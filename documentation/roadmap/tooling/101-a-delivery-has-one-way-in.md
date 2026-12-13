# A delivery has one way in

**Adopted.** What a manifest names from outside its package, a tree or a module, is fetched, held to its rules, hashed and filed by one owner, which `curios curate` and `curios pin` both ask. Today each has its own way through, so a rule one keeps the other does not: a fetch started by `git` changes the repository of the project that fetches, a re-pin runs a command its manifest states, two fetches of one tree fail each other, and a package whose pin has not moved may compile to another program. Thirteen defects were shown in `curios-package` between 2026-12-12 and 2026-12-13, and four causes hold them all.

**Its next step is a delivery, stage 1.**

## What is wrong today

**A source travels as bare text.** A `url`, a `rev` and a path are a `String` from the manifest to the command that takes them, so each rule on one is asked wherever somebody remembered to ask it.

- `optionless` (`curios-package/src/manifest.rs`) refuses a value that begins with `-`, and only the manifest's reader asks it. A pin reads its row off the document (`stated`, `curios-package/src/pin.rs`) and fetches first: a `rev` of `--upload-pack=touch <file>; git-upload-pack` makes `curios pin dependency dep --refresh --check` create the file. A foreign row's `url` reaches `curl` the same way.
- The rule of a plain relative path is written four times, in `plain_relative`, `plain_static` and the executable row's reader (`manifest.rs`) and in `plain` (`pin.rs`), and they differ: `[foreign.m.native] path = ""` passes `curios check`, and a `static` key `"index.html/"` passes the check that keeps the page's own names.

**A delivery is made twice over.** `curate` (`curate.rs`) and `pin` each stage, fetch, hash and file, in code of their own.

- `curate` stages at the digest's name with `fetching` after it, one path for every process, and begins by removing it; `pin` stages by its process's id. Two packages that name one tree, fetched at once, failed in twelve tries of twelve.
- A refusal of what arrived is placed by whoever found it: a symbolic link in a tree is reported at a path of the staging directory, which is gone, with neither the dependency nor its `url` named.
- A mismatched hash is answered with `curios pin dependency dep --refresh` whichever table the row stands in, and an umbrella's catalog has no row that command can write.
- The words of a `git` that cannot be run name `curate` as the only command that fetches.
- `pin` writes its manifest and then describes what it fetched, where the decision [A pin is derived by one command, and checked everywhere else](../../../curios-package/README.md#a-pin-is-derived-by-one-command-and-checked-everywhere-else) says that a fetch is described before its pin is written. And whether it would write is answered twice: `curios pin --check` says `unchanged`, exit 0, over a row whose leftover `url` the pin then removes.

**`git` is run as the user would run it, where its answer is meant to be the same on every machine.**

- It inherits the environment. `git` sets `GIT_DIR` for a hook of a linked worktree and for `git rebase --exec`, so a `curate` run there works on the project's own repository: its `HEAD` is left detached at the dependency's commit, and a remote `origin` names the dependency.
- It checks out as the user's configuration says. With `core.autocrlf = true`, what Git for Windows sets by default, an unchanged commit is refused `hash mismatch`.

**A delivered package may depend on what its hash does not cover.** A row is answered by its kind alone (`Walk::point`, `curios-package/src/graph.rs`, and the walk of `curate.rs`), and neither asks whether the package that wrote it was delivered by a pin.

- A package pinned by `git` whose manifest names a `path` outside its tree is accepted by `pin`, `curate` and `run`. With that directory's file edited, and the consumer's manifest and pin untouched, `curios run` prints the new text. An author who leaves `../base` in what they publish gives each consumer a refusal, or whatever stands there.
- Its `member = true` is answered by the umbrella of the consumer, so it compiles against the consumer's own package of that name, where the compiler's own words are that "a marker is answered by the umbrella whose `members` list the package that wrote it". `catalog = true` takes the same way, read in the code and not run.

**What the cabinet holds is read by two rules.** A module is hashed wherever it is used, and one that is missing is refused `unreadable file` with the cabinet's own path; a tree is taken as it stands, and one that is missing is refused `not fetched`, with the command that fetches it. A tree edited inside the cabinet is compiled as if it had been accepted.

## How peers answer it

- **Cargo** keeps the same hazard out where it runs the `git` program: it names the repository itself and removes the variables that say otherwise, since `git` sets `GIT_DIR` for what `git rebase` runs ([`sources/git/cli.rs`](https://doc.rust-lang.org/nightly/nightly-rustc/src/cargo/sources/git/cli.rs.html)).
- **Go** states the line endings of what it hashes, `-c core.autocrlf=input -c core.eol=lf`, and builds every `git` command through a type that tells its options from its operands ([`codehost/git.go`](https://github.com/golang/go/blob/master/src/cmd/go/internal/modfetch/codehost/git.go)).
- **Cargo** looks for a fetched package's `path` row in the repository it was fetched from, and on the disk only for a package that is itself on the disk ([`util/toml/mod.rs`](https://github.com/rust-lang/cargo/blob/rust-1.90.0/src/cargo/util/toml/mod.rs#L2389)). **Go** ignores a dependency's `replace`, the one line that may name a local path: "`replace` directives only apply in the main module's `go.mod` file and are ignored in other modules" ([Go Modules Reference](https://go.dev/ref/mod#go-mod-file-replace)).
- **To adopt:** the first two, and Cargo's rule for a `path`. Go's is not for Curios: a row passed over leaves the package's own name for it unanswered, where a refusal says why. **To avoid:** a list of variables Curios keeps by hand, where `git rev-parse --local-env-vars` prints the one `git` itself keeps; and dropping the user's configuration whole, which may hold how they sign in.

## The design

- **A source is a value that has passed its rule.** A repository's address, a revision, a module's address and a path inside a package are each a type made by one function, which refuses what the rule refuses. The manifest's reader and the pin both make them, and what fetches takes nothing else, so a value that was never checked cannot reach a command. One function reads a plain relative path by its components, and its callers word their own refusals.
- **One owner delivers.** It stages under the process's id, asks the transport, refuses what cannot be hashed, hashes, describes and files, and answers the digest and what it found. `curate` holds that digest to the row's; `pin` writes it into the row. Both are told of the same events in the same order: asked, arrived, described, filed.
- **A refusal of a delivery is the row's.** The row says which table it stands in, so it says which command mends it, or that none does. What was wrong in a tree is named by its path in the tree.
- **`git` is run in one function**, which names the repository and the work tree, drops the variables that would name another but for the three that carry configuration, and states the line endings of the checkout.
- **A pin computes its change once**: the keys it sets, those it clears and whether the row is new. `--check`, the write and the report read that.
- **A delivered package depends on what its hash covers**: a `git` row, whose own hash the tree states, or a `path` that stays inside the delivered tree, so a package and the one vendored beside it work as they do today. Any other row of it is refused at the consumer's row that pinned the package, naming the package and the row in it, since the consumer cannot edit that manifest. `pin` asks it of what it fetched, before it writes, and the walk of the graph asks it again.
- **The cabinet answers for what it holds in one place**, a tree or a module: what is missing is `not fetched`, with the row's source, its hash and `curios curate`.

## To decide

- **Whether a tree is hashed again where it is used.** Recommended: where a unit is compiled from it, and not where the unit is taken from the cabinet, which reads no source, so an ordinary build pays nothing. The other way is to leave a tree as it is and to say in the crate's `README.md` why a module is checked again and a tree is not.

## Stage 1: `git` touches nothing but what it was asked for, and no value reaches it as an option

The one function that runs `git`, and the types of a source, asked by the manifest's reader and by the pin. First, since both defects reach past the fetch: one changes the user's repository, the other runs what a manifest says.

**Check.** A fetch with `GIT_DIR` and `GIT_INDEX_FILE` set to a fixture's repository leaves its `HEAD`, its index and its remotes as they were. The `rev` above is refused with nothing run under `curate`, `pin --refresh` and `pin --refresh --check`, and a `url` that begins with `-` under each. One commit fetched with `core.autocrlf` set and without has one hash. An empty path is refused in each of the four places, and `"index.html/"` is the page's own name.

## Stage 2: one owner delivers

`curate` and `pin` ask it, and what each of them did for itself goes.

**Check.** Two fetches of one tree at once are both accepted. A tree that holds a symbolic link is refused at its row, the link named by its path in the tree, under both commands. A catalog's mismatched hash names no command. A pin whose write is refused has described what it fetched. Over a row with a leftover `url`, `--check` exits 1 and the pin says what it recorded.

## Stage 3: a delivered package depends on what its hash covers

**Check.** A pinned package with a `path` row out of its tree, absolute or climbing, with `member = true` and with `catalog = true`, is refused by `pin` with the manifest unwritten, and by `curate` and `check` where the pin was already written. A `path` to a sibling inside the delivered tree is accepted. `/std` and every package of the tests resolve as before.

## Stage 4: the cabinet answers for what it holds

**Check.** A package with a `url` row and an empty cabinet is refused `not fetched`, naming `curios curate`, before the program is built. The check of the decision above, once it is made.

## Retirement

`curios-package/README.md`'s decision on the pin states the one owner and what a source's type keeps; `documentation/usage.md` is held to what each command now prints. The twelve entries this specification takes are deleted from the tooling findings in the commit that files it. Once stage 4 lands, the specification is deleted.
