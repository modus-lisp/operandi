#!/usr/bin/env bash
# run-tests.sh — every operandi test, each with a time limit.  Exits 0 only if all pass:
# the inspect/ oracle suites (fitness.sh), t/'s Lisp tests, the launcher a person types
# (t/launcher-tests.sh), and on macOS the sandbox launcher's profile.
#
#   bash t/run-tests.sh
#
# A TIME LIMIT ON EACH, because the way these failed was not a FAIL line: confidential-tests hung
# in a connect nobody answered (seal's connect had no timeout), and a suite that never ends
# reads as "still running" rather than "broken".  OPERANDI_TEST_TIMEOUT moves the limit.
#
# Needs SBCL and a Quicklisp at ~/quicklisp (for the third-party systems); operandi's org
# siblings are found beside this checkout.
set -uo pipefail

HERE="$(cd "$(dirname "$0")" && pwd -P)"
LIMIT=${OPERANDI_TEST_TIMEOUT:-600}
QL="$HOME/quicklisp/setup.lisp"
rc=0

run() {  # run NAME CMD...
  local name=$1; shift
  printf '\n== %s\n' "$name"
  timeout "$LIMIT" "$@"
  local s=$?
  case $s in
    0)   echo "PASS $name" ;;
    124) echo "FAIL $name: no result after ${LIMIT}s"; rc=1 ;;
    *)   echo "FAIL $name (exit $s)"; rc=1 ;;
  esac
}

LISP=(sbcl --noinform --non-interactive --load "$QL" --load)

# The oracle suites: inspect/*-test.lisp, through fitness.sh (each its own SBCL, 240 s each).
run inspect-suites     bash "$HERE/../inspect/fitness.sh" "$HERE/.."
run rc-tests           "${LISP[@]}" "$HERE/rc-tests.lisp"
run confidential-tests "${LISP[@]}" "$HERE/confidential-tests.lisp"
run launcher           bash "$HERE/launcher-tests.sh"
if [ "$(uname -s)" = Darwin ]; then
  run sandbox-launcher bash "$HERE/sandbox-launcher-tests.sh"
else
  printf '\n== sandbox-launcher\nSKIP sandbox-launcher (macOS only: it renders a sandbox-exec profile)\n'
fi

[ "$rc" = 0 ] && printf '\noperandi: every test passed\n' || printf '\noperandi: FAILURES above\n'
exit "$rc"
