#!/bin/sh
# Binaryen's static library, built by the CMake at CMAKE and the system's C++ compiler from the source in SOURCE, whose directory names its version, in a directory of its own beside BUILD, and filed at LIBRARY with a record of what it was built of. Where the record says as much already, nothing is built: it names the source, this script, whose flags are the build's, and the compiler as it names itself, since two machines of one triple on different distributions build libraries that do not stand in for each other, and a checkout is copied from one to the other. The triple is LIBRARY's directory.
set -eu

[ "$#" -eq 4 ] || {
    echo "usage: binaryen.sh CMAKE SOURCE BUILD LIBRARY" >&2
    exit 1
}
cmake=$1
source=$2
build=$3
library=$4

# CMake would find one by itself; named here, the one recorded is the one that builds. It may be a command with arguments, `ccache c++`, as CMake reads `CXX`.
CXX=${CXX:-c++}
export CXX
compiler=$($CXX --version) || {
    echo "Binaryen is built by a C++ compiler, and \`$CXX\` runs none: install one, or name it in \`CXX\`" >&2
    exit 1
}
record="source=$(basename "$source")
recipe=$(cksum < "$0")
compiler=$(printf '%s\n' "$compiler" | head -n 1)"

if [ -f "$library" ] && [ -f "$library.record" ] && [ "$(cat "$library.record")" = "$record" ]; then
    exit 0
fi

mkdir -p "$(dirname "$build")" "$(dirname "$library")"
build=$(mktemp -d "$build.XXXXXX")
trap 'rm -rf "$build" "$library.$$"' EXIT
# A signal ends the script through that trap in every shell, which some run at an exit alone.
trap 'exit 130' INT
trap 'exit 143' TERM

# An assertion names the file it is written in, so the directories the source is kept and built in would be in every compiler that links the library: each mapped to a word, as the release's Rust is. CMake writes its flags as they are given it, so a path is quoted for the shell that runs them.
mapped="-ffile-prefix-map=\"$source\"=binaryen -ffile-prefix-map=\"$build\"=binaryen"
# A section for each function and each datum, so the compiler that links the library keeps the ones it reaches and no others.
flags="$mapped -ffunction-sections -fdata-sections"
# Binaryen runs on the thread that calls it, always: a header put before each of its C++ files answers its one question of how many threads to start, and asks the system every other. Why is `curios-binaryen/README.md`'s decision, "It runs on one thread".
cat > "$build/one_thread.h" <<'END'
#include <cstdlib>
#include <cstring>

inline char* curios_environment(const char* name) {
    static char one[] = "1";
    return std::strcmp(name, "BINARYEN_CORES") == 0 ? one : std::getenv(name);
}
#define getenv(name) curios_environment(name)
END
"$cmake" -S "$source" -B "$build" \
    -DCMAKE_BUILD_TYPE=Release \
    -DCMAKE_C_FLAGS="$flags" \
    -DCMAKE_CXX_FLAGS="$flags -include \"$build/one_thread.h\"" \
    -DBUILD_SHARED_LIBS=OFF \
    -DBUILD_TOOLS=OFF \
    -DBUILD_TESTS=OFF \
    -DENABLE_WERROR=OFF
"$cmake" --build "$build" --target binaryen --parallel "$(getconf _NPROCESSORS_ONLN)"

# Filed whole, by a rename, and recorded last, so a run cut short leaves no record of a library it did not file.
cp "$build/lib/libbinaryen.a" "$library.$$"
rm -f "$library.record"
mv -f "$library.$$" "$library"
printf '%s\n' "$record" > "$library.record"
