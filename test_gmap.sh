#!/usr/bin/env bash

set -u

repo_root=$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)
maps_dir="$repo_root/gibbon-compiler/examples/maps"

testing_dir="$repo_root/testing_gmap"

if [ ! -d "$testing_dir" ]; then
    mkdir "$testing_dir"
fi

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
    base_name=${file_name%.hs}

    echo "Running $file_name"
    run_gibbon -v3 -r --packed "examples/maps/$file_name" \
        &> "$testing_dir/${base_name}_results.txt"
done
