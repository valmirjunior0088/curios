# A delivery has one way in

**Adopted.** What a manifest names from outside its package, a tree or a module, is fetched, held to its rules, hashed and filed by one owner, which `curios curate` and `curios pin` both ask. Today each has its own way through, so a rule one keeps the other does not: a fetch started by `git` changes the repository of the project that fetches, a re-pin runs a command its manifest states, two fetches of one tree fail each other, one commit hashes otherwise on another machine, and a package whose pin has not moved may compile to another program. Refined on 2026-12-15, each defect shown again with the compiler built from `6bb9f19c3`: a tree is read from its commit and never checked out, no value reaches a program as an option whatever it begins with, a submodule is refused, and a tree in the cabinet is hashed again wherever the graph locates it.

**Its next step is a delivery, stage 1.**

## What is wrong today

**A value reaches a program where it is read as an option, and a path is read by four rules.**

- `curate` and `pin` hand a `git` URL and a `rev` to `git`, and a module's `url` to `curl` or `wget`, as bare operands, which each program reads as an option where it begins with `-`. `optionless` (`curios-package/src/manifest.rs`) refuses such a value where the manifest is read, and nothing else asks it: a pin reads its row off the document (`stated`, `curios-package/src/pin.rs`) and fetches first, so a `rev` of `--upload-pack=touch <file>; git-upload-pack` makes `curios pin dependency dep --refresh`, with `--check` or without, create the file, as `--rev=` that value does on the command line, and a foreign row's `url` of `--version` reaches `curl` as its flag.
- The rule of a plain relative path is written four times, in `plain_relative`, `plain_static` and the executable row's reader (`manifest.rs`) and in `plain` (`pin.rs`), each over `Path::components`, which reads `a//b`, `a/./b` and `a/b/` as `a/b`: `[foreign.m.native] path = ""` passes `curios check`, as do a gateway at `g.js/` and a `static` key `"index.html/"`, which the check that keeps the page's own names does not see; and `pin` writes a `\` of `--path` as `/`, naming another file on the platforms the toolchain builds for.

**A delivery is made twice over.** `curate` (`curate.rs`) and `pin` each stage, fetch, hash and file, in code of their own.

- `curate` stages at the digest's name with `fetching` after it, one path for every process, and begins by removing it; `pin` stages by its process's id. Two packages that name one tree, fetched at once, failed in twelve tries of twelve.
- A refusal of what arrived is placed by whoever found it: a symbolic link in a tree is reported at a path of the staging directory, `pinning.<pid>/alias.crs` or `<hash>.fetching/alias.crs`, which is gone, with neither the dependency nor its `url` named.
- A mismatched hash is answered with `curios pin dependency dep --refresh` whichever manifest the row stands in: an umbrella's catalog has no row that command can write, and a row of a delivered package's own manifest is its publisher's, which that command, run in the consumer, does not reach.
- The words of a `git` that cannot be run name `curate` as the only command that fetches, under `pin` too.
- `pin` writes its manifest and then describes what it fetched, where the decision [A pin is derived by one command, and checked everywhere else](../../../curios-package/README.md#a-pin-is-derived-by-one-command-and-checked-everywhere-else) says that a fetch is described before its pin is written: a pin whose write is refused never describes it. And whether it would write is answered twice: `curios pin --check` says `unchanged`, exit 0, over a row whose leftover `url` the pin then removes, saying `unchanged` again.

**A tree is what a checkout makes of it on the machine that fetched it.**

- `git` inherits the environment. It sets `GIT_DIR` for a hook of a linked worktree and for `git rebase --exec`, so a `curate` run there works on the project's own repository: its `HEAD` is left detached at the dependency's commit, its index holds the dependency's files, and a remote `origin` names the dependency.
- The checkout follows the user's configuration. With `core.autocrlf = true`, what Git for Windows sets by default, or a smudge filter configured for one a repository's attributes name, as git-lfs installs one, an unchanged commit is refused `hash mismatch`; with `core.symlinks = false`, a commit holding a symbolic link is pinned, where the default refuses it.
- A submodule is checked out as an empty directory, and the tree hashes as if it were not there.

**A delivered package may depend on what its hash does not cover.** A row is answered by its kind alone (`Walk::point`, `curios-package/src/graph.rs`, and the walk of `curate.rs`), and neither asks whether the package that wrote it was delivered by a pin.

- A package pinned by `git` whose manifest names a `path` outside its tree is accepted by `pin`, `curate` and `run`. With that directory's file edited, and the consumer's manifest and pin untouched, `curios run` prints the new text. An author who leaves `../base` in what they publish gives each consumer a refusal, or whatever stands there.
- Its `member = true` is answered by the umbrella of the consumer, so it compiles against the consumer's own package of that name, where the compiler's own words are that "a marker is answered by the umbrella whose `members` list the package that wrote it". `catalog = true` takes the same way, read in the code and not run.

**What the cabinet holds is read by two rules.** A module is hashed wherever it is used, and one that is missing is refused `unreadable file` with the cabinet's own path, read in the code; a tree is taken as it stands, and one that is missing is refused `not fetched`, with the command that fetches it. A tree edited inside the cabinet is compiled as if it had been accepted, and `curate`, which asks only whether its directory is there, never fetches it again.

## How peers answer it

- **Cargo** removes `GIT_DIR` and its siblings where it runs the `git` program, since `git` sets them for what `git rebase --exec` runs ([`sources/git/cli.rs`](https://doc.rust-lang.org/nightly/nightly-rustc/src/cargo/sources/git/cli.rs.html)).
- **Go** states the line endings of what it archives, `-c core.autocrlf=input -c core.eol=lf`, since a conversion broke its hashes ([golang/go#26229](https://golang.org/issue/26229)), and builds every `git` command through a type that tells its options from its operands ([`codehost/git.go`](https://github.com/golang/go/blob/master/src/cmd/go/internal/modfetch/codehost/git.go)).
- **Nix** weighed not running a repository's filters in `fetchGit` as "more reproducible, secure and potentially more efficient" ([NixOS/nix#4635](https://github.com/NixOS/nix/pull/4635)).
- **Cargo** looks for a fetched package's `path` row in the repository it was fetched from, and on the disk only for a package that is itself on the disk ([`util/toml/mod.rs`](https://github.com/rust-lang/cargo/blob/rust-1.90.0/src/cargo/util/toml/mod.rs#L2389)). **Go** ignores a dependency's `replace`, the one line that may name a local path: "`replace` directives only apply in the main module's `go.mod` file and are ignored in other modules" ([Go Modules Reference](https://go.dev/ref/mod#go-mod-file-replace)).
- **To adopt:** Cargo's dropped variables, Go's split of options from operands, and Cargo's rule for a `path`. **To go past:** Go's stated line endings are one setting of many, and a tree read from its commit, as Nix would read one, leaves none of them a say. Go's ignored `replace` is not for Curios: a row passed over leaves the package's own name for it unanswered, where a refusal says why. **To avoid:** a list of variables Curios keeps by hand, where `git rev-parse --local-env-vars` prints the one `git` itself keeps; and dropping the user's configuration whole, which holds how they reach a remote and sign in to it.

## The design

- **No value reaches a program as an option.** Every operand a delivery hands `git` follows `--end-of-options`, and every address it hands `curl` or `wget` follows `--`, so a value is read as what it is whatever it begins with: a `rev` that is no revision is refused by the fetch, as one the remote does not hold is. The manifest's rule that no `git` or `rev` begins with `-` goes, with the reason it had.
- **A path inside a package has one spelling**, read by one function over its `/`-separated segments, which refuses an empty one, `.`, `..` and a leading `/`; its callers word their own refusals.
- **A tree is read from its commit.** `git` fetches into a bare repository the delivery names, with no work tree and no index, and the commit's tree is listed and each file written as it was committed: no setting of the user's — line endings, filters, `core.symlinks`, a checkout hook — changes what is hashed, and how they reach a remote and sign in to it stays theirs. A symbolic link or a submodule is refused, named by its path in the tree. `git` runs without the variables `git rev-parse --local-env-vars` names, but for the three that carry configuration.
- **One owner delivers.** It stages in a directory it claims and never one it clears, asks the transport, refuses what cannot be hashed, hashes, describes and files, and answers the digest and what it found. `curate` holds that digest to the row's; `pin` writes it into the row. Both are told of the same events in the same order: asked, arrived, described, filed.
- **A refusal of a delivery is the row's.** The row says which table it stands in and whose manifest holds it, so it says which command mends it, or that none does: an umbrella's catalog row is written by hand, and a delivered package's rows by its publisher.
- **A pin computes its change once**: the keys it sets, those it clears and whether the row is new. `--check`, the write and the report read that.
- **A delivered package depends on what its hash covers**: a `git` row, whose own hash the tree states, or a `path` that stays inside the delivered tree, so a package and the one vendored beside it work as they do today. Any other row of it is refused at the consumer's row that pinned the package, naming the package and the row in it, since the consumer cannot edit that manifest. `pin` asks it of what it fetched, before it writes, and the walks of the graph ask it again.
- **The cabinet answers for what it holds in one place**, a tree or a module: what is missing is `not fetched`, with the row's source, its hash and `curios curate`, and what no longer hashes to its name is refused as altered, and fetched again by the next `curate`. A tree is hashed wherever the graph locates it, as a module is wherever it is read.

## Stage 1: `git` touches nothing but what it was asked for, and what it delivers is the commit

The path's one function, the operands of every fetch and the tree read from its commit, in the transport `curate` and `pin` already share. First, since its defects reach past the fetch: one changes the user's repository, one runs what a manifest says, and one makes a pin hold on one machine alone.

**Check.** A `curate` with `GIT_DIR` and `GIT_INDEX_FILE` naming a fixture's repository leaves its `HEAD`, its index and its remotes as they were. The `rev` above runs nothing under `curate`, `pin --refresh` and `pin --refresh --check` or on the command line, and a `url` that begins with `-` runs nothing either. One commit fetched with `core.autocrlf` set, with a smudge filter configured that its attributes name, and with neither has one hash, and one whose own attributes convert its text is delivered as committed; one holding a symbolic link is refused with `core.symlinks = false` as without it, and one holding a submodule is refused, each naming the path in the tree. An empty path, `a//b`, `a/./b` and `a/b/` are refused in each of the four places, `"index.html/"` with them.

## Stage 2: one owner delivers

`curate` and `pin` ask it, and what each of them did for itself goes.

**Check.** Two fetches of one tree at once are both accepted. A catalog row's mismatched hash names no command, and a `git` that cannot be run names no command as the only one that fetches. A pin whose write is refused has described what it fetched. Over a row with a leftover `url`, `--check` exits 1 and the pin says the key it removed.

## Stage 3: a delivered package depends on what its hash covers

**Check.** A pinned package with a `path` row out of its tree, absolute or climbing, with `member = true` and with `catalog = true`, is refused by `pin` with the manifest unwritten, and by `curate` and `check` where the pin was already written. A `path` to a sibling inside the delivered tree is accepted. A mismatched hash on a row of a delivered package's own manifest names no command. `/std` and every package of the tests resolve as before.

## Stage 4: the cabinet answers for what it holds

**Check.** A package with a `git` row, and one with a fetched module, are refused `not fetched` over an empty cabinet, naming `curios curate`, before the program is built. A tree or a module edited inside the cabinet is refused before anything is compiled from it, and the `curate` after it fetches it again.

## Retirement

Each stage restates what it moves in `curios-package/README.md` and `documentation/usage.md` as it lands: the decision on the pin comes to state the one owner, the operands and the tree read from its commit, with the alternatives weighed on 2026-12-15 among its rejections (a checkout with stated line endings, a type refusing a leading `-`, a submodule dropped); the decision that a manifest is read strictly loses its rule on a leading `-` and states a path's one spelling. Once stage 4 lands, the specification is deleted.
