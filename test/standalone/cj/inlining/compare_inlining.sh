build_cbc() {
    local source_dir="$1"
    local output_dir="$2"

    mkdir -p -- "$output_dir"
    printf 'Building %s\n' "$source_dir" >&2
    if ! (
        cd -- "$output_dir" &&
        cjc --emit-chir "$source_dir/main.cj" -o default.chir &&
        cbc-compiler default.chir
    ) >"$output_dir/build.log" 2>&1; then
        cat -- "$output_dir/build.log" >&2
        return 1
    fi
}

compare_inlining() (
    local source_root="$1"
    shift
    local runs="${RUNS:-10}"
    local launcher_bin="${LAUNCHER:-launcher}"
    local build_dir
    local variant run i elapsed
    local -a names=() bytecodes=() profiling=() totals=()

    if [[ ! "$runs" =~ ^[1-9][0-9]*$ ]]; then
        printf 'RUNS must be a positive integer, got: %s\n' "$runs" >&2
        return 1
    fi
    if ! command -v "$launcher_bin" >/dev/null 2>&1; then
        printf 'Launcher not found: %s\nSource cangjie/envsetup.sh or set LAUNCHER.\n' "$launcher_bin" >&2
        return 1
    fi

    build_dir="$(mktemp -d)"
    trap 'rm -rf -- "$build_dir"' EXIT

    use_release_engine
    for variant in "$@"; do
        build_cbc "$source_root/$variant" "$build_dir/$variant" || return 1
        names+=("$variant")
        bytecodes+=("$build_dir/$variant/default.cbc")
        profiling+=(false)
        totals+=(0)
    done

    # The profiler runs the exact same CBC as the baseline.
    names+=(regular-with-profiler)
    bytecodes+=("${bytecodes[0]}")
    profiling+=(true)
    totals+=(0)

    for i in "${!names[@]}"; do
        printf 'size    %-23s %s bytes\n' "${names[i]}:" "$(wc -c < "${bytecodes[i]}")"
    done
    printf '\n'
    for ((run = 1; run <= runs; ++run)); do
        for i in "${!names[@]}"; do
            if ! elapsed="$(CBCOPT="${CBCOPT:+$CBCOPT }cbc.profiler=${profiling[i]}" \
                "$launcher_bin" "${bytecodes[i]}")"; then
                printf 'Launcher failed for %s (run %d/%d)\n' "${names[i]}" "$run" "$runs" >&2
                return 1
            fi
            if [[ ! "$elapsed" =~ ^[0-9]+$ ]]; then
                printf 'Expected one integer from %s, got: %s\n' "${names[i]}" "$elapsed" >&2
                return 1
            fi
            totals[i]=$((totals[i] + 10#$elapsed))
            printf 'run %2d/%d  %-23s %s ms\n' "$run" "$runs" "${names[i]}:" "$elapsed"
        done
    done

    printf '\n'
    for i in "${!names[@]}"; do
        awk -v name="${names[i]}" -v total="${totals[i]}" -v runs="$runs" \
            'BEGIN { printf "average %-23s %.2f ms\n", name ":", total / runs }'
    done
)

# By default launcher uses the engine from the SDK environment.
use_release_engine() {
    local engine_dir="${CBC_RELEASE_ENGINE_DIR:-}"
    if [[ -n "$engine_dir" ]]; then
        if [[ ! -r "$engine_dir/libcbcengine.so" || ! -r "$engine_dir/cbc-intrinsics.cbc" ]]; then
            printf 'Missing libcbcengine.so or cbc-intrinsics.cbc in %s\n' "$engine_dir" >&2
            return 1
        fi
        export LD_LIBRARY_PATH="$engine_dir${LD_LIBRARY_PATH:+:$LD_LIBRARY_PATH}"
    fi
}
