#!/usr/bin/env bash
# Tests for scripts/retry.sh. CI runs it.
# Usage: retry-test.sh [path to retry.sh] (default: retry.sh next to this file)
set -u
RETRY="${1:-$(dirname "$0")/retry.sh}"
pass=0; fail=0
check() { # name expected actual
  if [ "$2" = "$3" ]; then pass=$((pass+1)); echo "PASS $1"; else fail=$((fail+1)); echo "FAIL $1: expected [$2] got [$3]"; fi
}
work=$(mktemp -d "${RETRY_TEST_TMP:-${TMPDIR:-/tmp}}/retry-test.XXXXXX")

# 1. Success at the first attempt: runs once, exit 0.
echo 0 > "$work/n"
bash "$RETRY" 3 0 -- bash -c 'n=$(($(cat '"$work"'/n)+1)); echo $n > '"$work"'/n; exit 0' >/dev/null 2>&1
check "success first: exit" 0 $?
check "success first: runs" 1 "$(cat "$work/n")"

# 2. Fails twice, then succeeds: runs 3 times, exit 0.
echo 0 > "$work/n"
bash "$RETRY" 3 0 -- bash -c 'n=$(($(cat '"$work"'/n)+1)); echo $n > '"$work"'/n; [ $n -ge 3 ]' >/dev/null 2>&1
check "success third: exit" 0 $?
check "success third: runs" 3 "$(cat "$work/n")"

# 3. Always fails: runs max attempts, returns the exit code of the last attempt.
echo 0 > "$work/n"
bash "$RETRY" 3 0 -- bash -c 'n=$(($(cat '"$work"'/n)+1)); echo $n > '"$work"'/n; exit 7' >/dev/null 2>&1
check "always fails: exit" 7 $?
check "always fails: runs" 3 "$(cat "$work/n")"

# 4. Arguments with spaces reach the command unchanged.
out=$(bash "$RETRY" 1 0 -- printf '%s|' "a b" c 2>/dev/null)
check "arguments" "a b|c|" "$out"

# 5. Waits the delay between attempts, not after the last one.
start=$(date +%s)
bash "$RETRY" 2 1 -- false >/dev/null 2>&1
el=$(( $(date +%s) - start ))
check "delay once (1-2 s)" yes "$([ $el -ge 1 ] && [ $el -le 2 ] && echo yes || echo no)"

# 6. Invalid usage: exit 2, command not run.
echo 0 > "$work/n"
bash "$RETRY" 0 0 -- bash -c 'echo 1 > '"$work"'/n' >/dev/null 2>&1
check "attempts 0: exit" 2 $?
check "attempts 0: not run" 0 "$(cat "$work/n")"
bash "$RETRY" x 0 -- true >/dev/null 2>&1;  check "attempts not a number: exit" 2 $?
bash "$RETRY" 2 -1 -- true >/dev/null 2>&1; check "delay negative: exit" 2 $?
bash "$RETRY" 2 0 true >/dev/null 2>&1;     check "no --: exit" 2 $?
bash "$RETRY" 2 0 -- >/dev/null 2>&1;       check "no command: exit" 2 $?

# 7. A message on stderr names each failed attempt.
err=$(bash "$RETRY" 2 0 -- false 2>&1 >/dev/null)
check "message attempt 1" yes "$(echo "$err" | grep -q 'Attempt 1/2 failed' && echo yes || echo no)"
check "message gives up" yes "$(echo "$err" | grep -q 'Attempt 2/2 failed' && echo yes || echo no)"

rm -rf "$work"
echo "passed: $pass, failed: $fail"
[ $fail -eq 0 ]
