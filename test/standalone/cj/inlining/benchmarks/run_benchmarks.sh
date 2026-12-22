#!/usr/bin/env bash

set -euo pipefail
shopt -s globstar nullglob

readonly root="$(cd -- "$(dirname -- "${BASH_SOURCE[0]}")" && pwd)"
scripts=("$root"/**/compare_with_inlined.sh)
if ((${#scripts[@]} == 0)); then
    echo 'No benchmark scripts found' >&2
    exit 1
fi

# Run sequentially so the benchmarks do not compete for CPU time.
status=0
for script in "${scripts[@]}"; do
    dir="${script%/*}"
    printf '\n=== %s ===\n' "${dir#"$root"/}"
    if bash "$script"; then
        printf 'Results: %s/results.txt\n' "$dir"
    else
        printf 'Benchmark failed: %s\n' "$dir" >&2
        status=1
    fi
done
exit "$status"
