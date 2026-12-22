#!/usr/bin/env bash

set -euo pipefail

readonly SCRIPT_DIR="$(cd -- "$(dirname -- "${BASH_SOURCE[0]}")" && pwd)"
source "$SCRIPT_DIR/../../compare_inlining.sh"

compare_inlining "$SCRIPT_DIR" regular abs-inlined abs-compute-inlined | tee "$SCRIPT_DIR/results.txt"
