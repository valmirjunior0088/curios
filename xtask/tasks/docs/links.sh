#!/bin/sh
# Every link a Markdown file or a Rust comment of the tree writes leads somewhere: a relative link to a tracked file or a directory of them, and an anchor to a heading of the file it names, read off its headings as a renderer makes their anchors. A link is text no compiler reads, so a moved file or a renamed heading fails nothing until it is put to the tree here. Every departure is reported, a line each, and the step fails where there is one.
#
# Arguments, as `docs links` hands them over: the Markdown files and the Rust ones.
set -eu

cd "$(git rev-parse --show-toplevel)"

wrong=$(mktemp)
places=$(mktemp)
targets=$(mktemp)
trap 'rm -f "$wrong" "$places" "$targets"' EXIT

# Every tracked file and every directory holding one, a line each: what a link may lead to.
git ls-files | awk -F/ '{ path = $1; print path; for (i = 2; i <= NF; i++) { path = path "/" $i; print path } }' | sort -u > "$places"

# Whether `$1` is a tracked file or a directory of tracked files.
held() {
    grep -qxF -- "$1" "$places"
}

# Every link target the files write past a front matter and outside fenced blocks and code spans, a line each, before the file it stands in. A Rust file is read by its comment lines alone, and a target there with neither a `/` nor a `.` names an item, which `docs build` follows.
links() {
    awk '
        FNR == 1 { rust = FILENAME ~ /\.rs$/; fenced = 0; matter = !rust && $0 == "---"; if (matter) next }
        rust && !sub(/^[ \t]*\/\/[\/!]?/, "") { fenced = 0; next }
        matter { if ($0 == "---") matter = 0; next }
        /^[ \t]*```/ { fenced = !fenced; next }
        fenced { next }
        {
            line = $0
            gsub(/`[^`]*`/, "", line)
            while ((at = index(line, "](")) > 0) {
                line = substr(line, at + 2)
                shut = index(line, ")")
                if (shut == 0) break
                target = substr(line, 1, shut - 1)
                if (rust && target !~ /[.\/]/) continue
                if (target != "" && index(target, "://") == 0 && index(target, " ") == 0 && index(target, "mailto:") != 1) print target, FILENAME
            }
        }
    ' "$@"
}

# The anchors a renderer makes of a file's headings, a line each: a heading lowercased, its punctuation dropped but for `-` and `_`, its spaces made `-`, and a repeated one numbered.
anchors() {
    awk '
        /^[ \t]*```/ { fenced = !fenced; next }
        fenced { next }
        /^#+[ \t]/ {
            heading = $0
            sub(/^#+[ \t]+/, "", heading)
            sub(/[ \t]+#*[ \t]*$/, "", heading)
            gsub(/\]\([^)]*\)/, "", heading)
            heading = tolower(heading)
            gsub(/[^[:alnum:] _-]/, "", heading)
            gsub(/ /, "-", heading)
            anchor = heading
            if (seen[heading]++) anchor = heading "-" (seen[heading] - 1)
            print anchor
        }
    ' "$1"
}

# `$2` without its `.` and `..` segments, as a link from the directory `$1` reads it: one that climbs past the root keeps the `..` it is left with, and so names nothing of the tree.
resolved() {
    printf '%s/%s\n' "$1" "$2" | awk -F/ '{
        n = 0
        for (i = 1; i <= NF; i++) {
            if ($i == "" || $i == ".") continue
            if ($i == ".." && n > 0 && kept[n] != "..") { n--; continue }
            kept[++n] = $i
        }
        out = ""
        for (i = 1; i <= n; i++) out = out (i > 1 ? "/" : "") kept[i]
        print out
    }'
}

# Written whole before one is read: a file that cannot be opened ends the step, where a pipe would hand on what came before it and lose the failure.
links "$@" > "$targets"

while read -r target file; do
    path=${target%%#*}
    anchor=
    case $target in *#*) anchor=${target#*#} ;; esac
    case $path in
        '') named=$file ;;
        *) named=$(resolved "$(dirname "$file")" "$path") ;;
    esac
    # A link within its file names a heading of the file it is written in, which is there.
    if [ -n "$path" ] && ! held "$named"; then
        echo "$file: the link \`$target\` leads nowhere" >> "$wrong"
        continue
    fi
    case $named in *.md) ;; *) continue ;; esac
    if [ -n "$anchor" ] && ! anchors "$named" | grep -qxF -- "$anchor"; then
        echo "$file: the link \`$target\` names no heading of \`$named\`" >> "$wrong"
    fi
done < "$targets"

if [ -s "$wrong" ]; then
    cat "$wrong" >&2
    exit 1
fi
