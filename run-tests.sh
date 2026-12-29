#!/usr/bin/env bash
# Run all tests, and the random ones with many different seeds, in parallel.
#
# usage: run-tests.sh [NUMBER OF SEEDS] [FIRST SEED]
#
# The first seed is random by default. Set JOBS to change how many tests run at
# once, and CRDT_TEST_ROUNDS to change how long each random test is.
set -euo pipefail

seeds=${1:-60}
first=${2:-$RANDOM}
jobs=${JOBS:-$((($(nproc) + 1) / 2))}
export CRDT_TEST_ROUNDS=${CRDT_TEST_ROUNDS:-8}

source=$(dirname "$(realpath "${BASH_SOURCE[0]}")")
work=$(mktemp -d -t crdt-tests-XXXXXX)
export work
mkdir "$work/logs"
cp "$source"/*.el "$work"
cd "$work"

if ! emacs -Q --batch -L . -f batch-byte-compile ./*.el >logs/compile 2>&1; then
    cat logs/compile
    exit 1
fi

run_one() {
    local seed=$1 test=$2
    local log="$work/logs/$test-$seed"
    if CRDT_TEST_SEED=$seed timeout 120 emacs -Q --batch -L . -l crdt-durable-test \
        --eval "(ert-run-tests-batch-and-exit '$test)" >"$log" 2>&1 &&
        # ERT doesn't consider it a failure when a test is aborted by `quit'
        grep -q '^Ran 1 tests, 1 results as expected' "$log"; then
        echo "ok   $test $seed"
    else
        echo "FAIL $test $seed (see $log)"
        return 1
    fi
}
export -f run_one

echo "Running $seeds seeds starting from $first, $jobs at a time"
if {
    sed -n 's/^(ert-deftest \([^ ]*\).*/0 \1/p' crdt-durable-test.el | grep -vE 'crdt-test(-org|-phone)?-random(-network)?$|^$'
    for ((seed = first; seed < first + seeds; seed++)); do
        echo "$seed crdt-test-random"
        echo "$seed crdt-test-org-random"
        echo "$seed crdt-test-org-random-network"
        echo "$seed crdt-test-phone-random"
    done
} | xargs -P "$jobs" -L 1 bash -c 'run_one "$@"' run_one; then
    echo "All tests passed"
    rm -r "$work"
else
    echo "Some tests failed, logs are in $work/logs"
    exit 1
fi
