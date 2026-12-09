#!/bin/sh
# Each package beneath the prelude's build held to one feature set a version in the compiler's build. The prelude's build script and the program resolve a dependency's features each over its own graph, so a package the two reach at two feature sets is built twice, and every crate above it with it: the checkers, which the script links and the program links again. Cargo lists a package once for each feature set it is built at; one of the script's listed at two is named with both, and a row of the root manifest asking the union, which `curios-package` takes, settles it. Cargo's tree lists `serde` at one feature set where the build makes two, so that one this does not see.
set -eu

cd "$(git rev-parse --show-toplevel)"

beneath=$(mktemp)
trap 'rm -f "$beneath"' EXIT
cargo tree --locked --package curios-prelude-build --edges normal --prefix none --format '{p}' |
    awk 'NF { print $1 " " $2 }' | sort -u >"$beneath"

cargo tree --locked --duplicates --package curios --edges normal,build --prefix none --format '{p} [{f}]' |
    awk -v beneath="$beneath" '
        BEGIN { while ((getline line < beneath) > 0) script[line] = 1 }
        NF == 0 || $NF == "(*)" { next }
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
                    printf "%s is built at %d feature sets:%s\n", package, count[package], sets[package]
                    failed = 1
                }
            }
            exit failed
        }
    '
