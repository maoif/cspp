#!/bin/sh
# Verify single-target Make invocations and test-file selection.
set -eu

project_root=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd)
output=$(mktemp)
error=$(mktemp)
trap 'rm -f "$output" "$error"' EXIT HUP INT TERM

check_quiet() {
    # Compile serially so the build messages have a deterministic order.
    if ! make -j1 "$@" test queue.ss stack.ss queue.ss \
        </dev/null >"$output" 2>"$error" || [ -s "$error" ]; then
        cat "$output" "$error" >&2
        exit 1
    fi
    diff -u - "$output" >&2
}

for directory in "$project_root/tests" "$project_root"; do
    # List and validate suites without consulting build artifacts.
    make -C "$directory" list-tests >"$output" 2>"$error"
    test ! -s "$error"
    grep -q '^Default suites$' "$output"
    grep -q '^Opt-in suites$' "$output"
    grep -Fq 'make test vector.ss list.ss' "$output"

    # Put -W on every recursive Make command so both suites are recompiled.
    check_quiet -C "$directory" 'MAKE=make -W ../tests/queue.ss -W ../tests/stack.ss' <<'EOF'
compiling queue.ss
compiling stack.ss
testing queue.ss
testing stack.ss
testing queue.ss
EOF

    # The cached run only reports the start of each selection, including repeats.
    check_quiet -C "$directory" <<'EOF'
testing queue.ss
testing stack.ss
testing queue.ss
EOF

    # Run serially to check each verbose start and finish in selection order.
    make -C "$directory" test-verbose queue.ss stack.ss TEST_JOBS=1 \
        >"$output" 2>"$error"
    actual=$(sed -n '/^testing /p; /^== finished .* ==$/p' "$output")
    expected=$(cat <<'EOF'
testing queue.ss
== finished queue.so ==
testing stack.ss
== finished stack.so ==
EOF
    )
    if [ "$actual" != "$expected" ]; then
        printf '%s\n' 'Unexpected verbose test progress:' "$actual" >&2
        exit 1
    fi
    grep -q '^Expected error in mat queue:' "$output"

    # Error cases: helper paths, missing files, names without .ss, and .so are invalid.
    for invalid in net/fixtures/net-common.ss mat/fixtures/mat-requires-fixture.ss \
        mat/fixtures/coverage-init.ss missing.ss vector vector.so; do
        if make -C "$directory" test "$invalid" \
            >"$output" 2>"$error"; then
            printf '%s\n' "invalid test argument was accepted: $invalid" >&2
            exit 1
        fi
        grep -Fq "unsupported test file(s): $invalid" "$error"
        # Argument rejection must happen before any build or test recipes run.
        test ! -s "$output"
    done

    # Error case: two Make targets must be rejected before either recipe runs.
    if make -C "$directory" -j2 test clean test \
        >"$output" 2>"$error"; then
        printf '%s\n' 'multiple Make targets were accepted' >&2
        exit 1
    fi
    grep -Fq 'specify only one Make target per invocation' "$error"
    test ! -s "$output"
done
