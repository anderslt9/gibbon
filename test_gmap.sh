#!/usr/bin/env bash

set -euo pipefail

filter="${1:-}"

if [ "$#" -gt 1 ]; then
    echo "Usage: $0 [filename-substring]" >&2
    exit 2
fi

repo_root=$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)
maps_dir="$repo_root/gibbon-compiler/examples/maps"

testing_dir="$repo_root/testing_gmap"
build_dir="$testing_dir/build"

mkdir -p "$build_dir"
matched=0

cd "$repo_root/gibbon-compiler"
export GIBBONDIR="$repo_root"

if command -v gibbon >/dev/null 2>&1; then
    run_gibbon() {
        gibbon -- "$@"
    }
else
    run_gibbon() {
        cabal run exe:gibbon -- "$@"
    }
fi

for source_file in "$maps_dir"/*.hs; do
    [ -e "$source_file" ] || continue

    file_name=$(basename "$source_file")
    if [[ -n "$filter" && "$file_name" != *"$filter"* ]]; then
        continue
    fi

    base_name=${file_name%.hs}
    matched=1

    echo "Running $file_name"
    run_gibbon -v3 -r --packed "examples/maps/$file_name" \
        --cfile "$build_dir/${base_name}.c" \
        --exefile "$build_dir/${base_name}.exe" \
        &> "$testing_dir/${base_name}_results.txt"
done

if [ "$matched" -eq 0 ]; then
    echo "No map test files matched: $filter" >&2
    exit 1
fi
