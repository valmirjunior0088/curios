#!/bin/sh
# The release dance: the workspace's version, the lock file beside it, the compiler version of each package the tree holds and each the usage writes, one commit, one tag, and the one push that publishes both or neither, along with whatever else `main` had not published yet.
#
# Invoking it is the intent to publish: `.github/workflows/release.yml` fires on a `release/*` tag and creates the public release, so once every refusal below has passed the dance runs to its end without asking again. Nothing here builds and nothing here undoes: the check workflow has already had its say on the commits being released, and wherever it ends short of that it says what is done, and what would undo or complete it.
#
# Arguments, as `cargo xtask release --bump <bump>` hands them over: the bump — `patch`, `minor`, `major` or a version — then the usage, whose examples write the compiler it is read beside, then the manifests it moves, the workspace's, whose `[workspace.package]` version every crate inherits and whose lock stands beside it, and one or more packages', whose `compiler` follows that version.
set -eu

cd "$(git rev-parse --show-toplevel)"

bump=$1
usage=$2
workspace=$3
shift 3
# The packages' manifests, which the arguments are from here on, in a line of prose.
packages=$*
case $workspace in
    */*) lock=${workspace%/*}/Cargo.lock ;;
    *) lock=Cargo.lock ;;
esac

refuse() {
    echo "$*" >&2
    exit 1
}

# The value the field `$3` of the table `$2` of the file `$1` holds, the empty table being the file's top; fail where the table holds no such field.
field_of() {
    awk -v table="$2" -v field="$3" '
        BEGIN { inside = (table == "") }
        /^\[/ { inside = ($0 == table) }
        inside && index($0, field " = \"") == 1 { value = substr($0, length(field) + 5); sub(/"$/, "", value); print value; found = 1; exit }
        END { if (!found) exit 1 }
    ' "$1"
}

current=$(field_of "$workspace" '[workspace.package]' version) ||
    refuse "$workspace states no [workspace.package] version"

# Whether `$1` is a version as every tag of this repository spells one: three numbers that print back as they arrived, so a prerelease, a sign, surrounding space and a leading zero are each refused.
is_version() {
    printf '%s\n' "$1" | grep -Eq '^(0|[1-9][0-9]*)\.(0|[1-9][0-9]*)\.(0|[1-9][0-9]*)$'
}

# Whether the version `$1` is above the version `$2`: sorted field by field, each as a number, it comes last and is not `$2`.
above() {
    [ "$1" != "$2" ] &&
        [ "$(printf '%s\n%s\n' "$2" "$1" | sort -t. -k1,1n -k2,2n -k3,3n | tail -n 1)" = "$1" ]
}

# The version

is_version "$current" ||
    refuse "$workspace states the version \`$current\`, which is no release version; a version is three numbers, \`major.minor.patch\`"
major=${current%%.*}
minor_and_patch=${current#*.}
minor=${minor_and_patch%%.*}
patch=${minor_and_patch#*.}

# A minor bump zeroes the patch and a major bump zeroes both, so the rest of the range being left is abandoned rather than resumed.
next_patch=$major.$minor.$((patch + 1))
next_minor=$major.$((minor + 1)).0
next_major=$((major + 1)).0.0

# A bump that is neither a word nor a version is answered with the three it could have been: a release is not cut from a guess.
case $bump in
    patch) target=$next_patch ;;
    minor) target=$next_minor ;;
    major) target=$next_major ;;
    *)
        is_version "$bump" ||
            refuse "not a release: \`$bump\`; $current is current — patch $next_patch, minor $next_minor, major $next_major"
        target=$bump
        ;;
esac
tag=release/$target

above "$target" "$current" || refuse "$target is not above $current, the version in the manifest"

# What must hold before anything is written

# The compiler and the packages written for it move together, so a stale declaration is refused before any manifest is written.
for package in "$@"; do
    compiler=$(field_of "$package" '' compiler) ||
        refuse "$package states no compiler"
    [ "$compiler" = "$current" ] ||
        refuse "$package declares compiler \"$compiler\", which must match the workspace version $current before a release"
done

# Each version the usage's examples of a manifest state, as a `compiler` is written: the version alone, or the oldest.
stated=$(grep -Eo 'compiler = "(>= )?[^"]*"' "$usage" | sed 's/^compiler = "\(>= \)\{0,1\}//; s/"$//' | sort -u)
[ "$stated" = "$current" ] ||
    refuse "the examples in $usage state the compiler \"$(printf '%s' "$stated" | tr '\n' ' ')\", which must match the workspace version $current before a release"

# What the bump would leave behind: the version written there in any way but the one it moves.
example="compiler = \"\(>= \)\{0,1\}$major\.$minor\.$patch\""
unmoved=$(sed "s/$example//g" "$usage" | grep -nF "$current") || true
[ -z "$unmoved" ] || refuse "$usage writes $current where no example states it as a compiler, and the bump would leave it behind: $unmoved"

dirty=$(git status --porcelain)
[ -z "$dirty" ] || refuse "the tree is not clean, and a release must not carry uncommitted work:
$dirty"

branch=$(git rev-parse --abbrev-ref HEAD)
[ "$branch" = main ] || refuse "a release is cut from main, not $branch"

git fetch origin main

# Commits `main` has not published are pushed by the dance, not refused by it: the push carries them with the bump. Asked first, since what a stopped release is completed by is a push `origin` would refuse until they are pulled.
unpulled=$(git rev-list --count HEAD..origin/main)
[ "$unpulled" = 0 ] ||
    refuse "origin/main holds $unpulled commit(s) this tree does not, so the push would be refused after the tag was written; pull before cutting a release"

# The tags of the two versions as `origin` holds them, asked of it: this machine's may be a stray one or one never pushed, and the fetch above brings none that stands on a commit off `main`.
held=$(git ls-remote origin "refs/tags/release/$current" "refs/tags/$tag")
origin_holds() {
    printf '%s\n' "$held" | cut -f 2 | grep -qxF "refs/tags/$1"
}

# Every version the manifests have stated is a release, so `origin` holds the tag of the current one. Where it does not, that release was stopped before its tag was pushed, and another cut over it would publish both and release the later alone.
origin_holds "release/$current" ||
    refuse "origin holds no release/$current, so the release of $current was never published; \`git tag -f release/$current\` on the commit of its bump, then \`git push --atomic origin main release/$current\`, is what completes it"

! origin_holds "$tag" || refuse "origin holds $tag already, so that version was cut"
[ -z "$(git tag --list "$tag")" ] || refuse "$tag is already a tag, so that version was cut"

# The bump, read back

# Set the field `$3` of the table `$2` of the file `$1` from `$4` to `$5`, every other line kept and the file ending in one newline, the empty table being the file's top; fail where the field does not hold `$4` there.
set_field() {
    written=$(awk -v table="$2" -v field="$3" -v from="$4" -v to="$5" '
        BEGIN { inside = (table == "") }
        /^\[/ { inside = ($0 == table) }
        inside && $0 == field " = \"" from "\"" { $0 = field " = \"" to "\""; set = 1 }
        { print }
        END { if (!set) exit 1 }
    ' "$1") && printf '%s\n' "$written" > "$1"
}

# Whatever ends the script from the first write on says how far it came, and what would undo or complete it: `left` is that of the last step done. The tree was clean, so what git holds of the files is what they were.
left="nothing is committed; \`git checkout -- $workspace $lock $packages $usage\` is what would undo what the bump wrote"
stopped() {
    status=$?
    trap - EXIT
    echo "$left" >&2
    exit "$status"
}
trap stopped EXIT
trap 'exit 130' INT
trap 'exit 143' TERM

set_field "$workspace" '[workspace.package]' version "$current" "$target" ||
    refuse "$workspace states no [workspace.package] version \"$current\""
for package in "$@"; do
    set_field "$package" '' compiler "$current" "$target" ||
        refuse "$package states no compiler \"$current\""
done

written=$(sed "s/$example/compiler = \"\1$target\"/g" "$usage")
printf '%s\n' "$written" > "$usage"

cargo update --workspace --offline

# The write is checked by reading it back: exactly the manifests, the lock and the usage changed, and each changed line is the field the release owns there, or, in the usage, writes one.
changed=$(git diff --name-only | sort | tr '\n' ' ')
moved=$(printf '%s\n' "$workspace" "$lock" "$usage" "$@" | sort | tr '\n' ' ')
[ "$changed" = "$moved" ] ||
    refuse "the bump changed $changed not $moved alone"

# Refuse where a changed line of the files after `$1` is not the field `$1` moved from the current version to the target.
changes_only() {
    field=$1
    shift
    offending=$(git diff -- "$@" | grep -E '^[+-]' | grep -Ev '^(\+\+\+|---) ' |
        grep -vxF -e "+$field = \"$target\"" -e "-$field = \"$current\"" | head -n 1) || true
    [ -z "$offending" ] || refuse "the bump changed a line that is not the $field: $offending"
}

changes_only version "$workspace" "$lock"
changes_only compiler "$@"
offending=$(git diff -- "$usage" | grep -E '^[+-]' | grep -Ev '^(\+\+\+|---) ' | grep -Ev 'compiler = "(>= )?[0-9.]+"' | head -n 1) || true
[ -z "$offending" ] || refuse "the bump changed a line of $usage that writes no compiler: $offending"

# Publishing

git commit "$workspace" "$lock" "$usage" "$@" -m "Bump the version to $target"
left="the bump is committed and not tagged; \`git reset --keep HEAD~1\` is what would undo it"

git tag "$tag"
left="the bump is committed and tagged here; \`git push --atomic origin main $tag\` is what completes it, and \`git tag -d $tag\`, then \`git reset --keep HEAD~1\`, is what would undo it where origin took neither"

# Both or neither, so the version is never on `main` with no release cut of it.
git push --atomic origin main "$tag"
trap - EXIT INT TERM

printf '\ncut %s at %s\n' "$tag" "$(git rev-parse HEAD)"

# The release is cut by now, so a missing `gh` must not end the dance in failure and say otherwise.
gh run list --workflow release.yml --limit 1 ||
    echo "release.yml is building it; \`gh run list --workflow release.yml\` follows it"
