#!/bin/bash
# Builds the benchmark and, as libraries for it, these versions of nanovg:
#   gl-old, mtl-old  the given git revision, without batching
#   gl-new, mtl-new  src/
#   mtl-levels       src_batch/, the experiment with various levels of batching (only if it exists)
set -e
here="$(cd "$(dirname "$0")" && pwd)"
repo="$here/../.."
out="${1:?usage: build.sh <output dir> [git revision to compare with]}"
mkdir -p "$out/old"
out="$(cd "$out" && pwd)"
git -C "$repo" archive "${2:-9de41ee}" src | tar -x -C "$out/old"

build() {
    local name="$1" src="$2"; shift 2
    local flags="-O3 -DNDEBUG -fvisibility=hidden -Wno-deprecated -Wno-deprecated-declarations -I$src $*" objects=()
    if [[ "$name" == mtl-* ]]; then
        flags="$flags -DNANOVG_METAL_IMPLEMENTATION=1 -DMNVG_CLASS_SUFFIX=${name#mtl-}"
        clang -fobjc-arc $flags -c "$src/nanovg_mtl.m" -o "$out/$name-mtl.o"
        objects+=("$out/$name-mtl.o" -framework Metal -framework QuartzCore)
    else
        flags="$flags -DNANOVG_GL3_IMPLEMENTATION=1"
        objects+=(-framework OpenGL)
    fi
    clang++ -std=c++20 -fobjc-arc $flags -dynamiclib "$here/backend.mm" "$src/nanovg.cpp" "$src/nanovg_async.cpp" "${objects[@]}" \
        -framework Cocoa -framework CoreText -o "$out/$name.dylib"
}

clang++ -std=c++20 -O3 -fobjc-arc "$here/bench.mm" -framework Cocoa -framework ImageIO -o "$out/bench" &
build gl-old "$out/old/src" &
build gl-new "$repo/src" &
build mtl-old "$out/old/src" &
build mtl-new "$repo/src" &
if [ -d "$repo/src_batch" ]; then
    (cd "$repo/src_batch" && xxd -i nanovg_mtl_shaders.metal > nanovg_mtl_shader_source.h)
    build mtl-levels "$repo/src_batch" -DBENCH_BATCH=1 &
fi
for job in $(jobs -p); do wait "$job"; done
