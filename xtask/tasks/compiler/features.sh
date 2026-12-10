#!/bin/sh
# Each package beneath the prelude's build held to one feature set a version in the compiler's build, and each of the workspace's among them in each member's own test build. The prelude's build script and the program resolve a dependency's features each over its own graph, so a package the two reach at two feature sets is built twice, and every crate above it with it: the checkers, which the script links and the program links again. Cargo lists a package once for each feature set it is built at; one of the script's listed at two is named with both and with the graph it is listed in. In the compiler's build a row of the root manifest asking the union, which `curios-package` takes, settles it. In a member's test build a package of the workspace differs by `test-support`, which a member above the prelude asks of the prelude and the prelude carries to its build script, so a member named here lacks that row; a package of another's is left to that build, where it doubles no crate of the workspace. Cargo's tree lists `serde` at one feature set where the build makes two, so that one this does not see.
set -eu

cd "$(git rev-parse --show-toplevel)"

beneath=$(mktemp)
trap 'rm -f "$beneath"' EXIT
cargo tree --locked --package curios-prelude-build --edges normal --prefix none --format '{p}' |
    awk 'NF { print $1 " " $2 }' | sort -u >"$beneath"

# The packages beneath the prelude's build that the graph on standard input lists at two feature sets, each named under `$1`, what the graph is of: every one, or the workspace's alone, which Cargo lists with their path, where `$2` is `own`.
held() {
    awk -v beneath="$beneath" -v graph="$1" -v which="$2" '
        BEGIN { while ((getline line < beneath) > 0) script[line] = 1 }
        NF == 0 || $NF == "(*)" { next }
        which == "own" && $3 !~ /^\(\// { next }
        {
            package = $1 " " $2
            if ((package in script) && !((package, $NF) in seen)) {
                seen[package, $NF] = 1
                sets[package] = sets[package] "\n    " $NF
                count[package] += 1
            }
        }
        END {
            for (package in count) {
                if (count[package] > 1) {
                    printf "in %s, %s is built at %d feature sets:%s\n", graph, package, count[package], sets[package]
                    failed = 1
                }
            }
            exit failed
        }
    '
}

failed=0
cargo tree --locked --duplicates --package curios --edges normal,build --prefix none --format '{p} [{f}]' |
    held "the compiler's build" every || failed=1

# A member's own tests, built with no other member's: the graph `cargo xtask compiler test --package <member>` resolves.
for member in $(cargo tree --locked --workspace --depth 0 --prefix none --format '{p}' | awk '$1 ~ /^curios/ { print $1 }' | sort -u); do
    # Quiet, since a member whose graph lists no package twice is what holds, and Cargo warns that it prints nothing.
    cargo tree --quiet --locked --duplicates --package "$member" --edges normal,build,dev --prefix none --format '{p} [{f}]' |
        held "$member's test build" own || failed=1
done

exit "$failed"
