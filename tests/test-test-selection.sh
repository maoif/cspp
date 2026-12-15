#!/bin/sh
# Verify single-target Make invocations and test-file selection.
set -eu

project_root=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd)
output=$(mktemp)
error=$(mktemp)
trap 'rm -f "$output" "$error"' EXIT HUP INT TERM

for directory in "$project_root/tests" "$project_root"; do
    # TEST_FILES selects exactly these suites.
    if ! make --no-print-directory -C "$directory" test TEST_FILES='vector.ss list.ss' \
        >"$output" 2>"$error"; then
        cat "$output" >&2
        cat "$error" >&2
        exit 1
    fi
    actual=$(sed -n '/^== finished .* ==$/p' "$output" | sort)
    expected=$(printf '%s\n' '== finished list.so ==' '== finished vector.so ==')
    if [ "$actual" != "$expected" ]; then
        printf '%s\n' 'selected test invocation ran an unexpected test set' "$actual" >&2
        exit 1
    fi
    # Both entry points use the existing CSPP build.
    if grep -Eq 'CSPP build options|Optional libraries' "$output"; then
        printf '%s\n' 'test invocation configured a CSPP build' >&2
        exit 1
    fi

    # Helper sources, fixtures, missing files, names without .ss, and .so are invalid.
    for invalid in net-common.ss mat-requires-fixture.ss coverage-init.ss \
        missing.ss vector vector.so; do
        if make --no-print-directory -C "$directory" test "TEST_FILES=$invalid" \
            >"$output" 2>"$error"; then
            printf '%s\n' "invalid test argument was accepted: $invalid" >&2
            exit 1
        fi
        grep -Fq "unsupported test file(s): $invalid" "$error"
        # Argument rejection must happen before any build or test recipes run.
        test ! -s "$output"
    done

    # Error case: two Make targets must be rejected before either recipe runs.
    if make --no-print-directory -C "$directory" -j2 test clean \
        >"$output" 2>"$error"; then
        printf '%s\n' 'multiple Make targets were accepted' >&2
        exit 1
    fi
    grep -Fq 'specify only one Make target per invocation' "$error"
    test ! -s "$output"
done
