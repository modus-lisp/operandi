#!/usr/bin/env bash
# launcher-tests.sh — bin/operandi, the way a person runs it: build a core, then start from it.
#
#   bash t/launcher-tests.sh
#
# The Lisp tests load operandi into a REPL and call it, so nothing checked the thing a person
# actually types: the core bin/operandi dumps, and the CLI started from it with no init files.
# What this pins:
#   1. the core builds from this checkout, and --help from it prints the usage and exits 0;
#   2. a one-shot task against a backend that is not there fails CLEANLY -- a message and
#      exit 2, not a backtrace and not a hang;
#   3. both of those within a time limit, so a hang is a failure here rather than a stuck run.
#
# The core is built in a scratch directory (OPERANDI_CORE), never over the operandi.core a
# running session was started from, and from THIS checkout's workspace (CL_SOURCE_REGISTRY),
# not whatever Quicklisp's local-projects point at.
set -uo pipefail

HERE="$(cd "$(dirname "$0")" && pwd -P)"
ROOT="$(cd "$HERE/.." && pwd -P)"
WORKSPACE="$(cd "$ROOT/.." && pwd -P)"
LIMIT=${OPERANDI_LAUNCHER_TIMEOUT:-300}

WORK=$(mktemp -d "${TMPDIR:-/tmp}/operandi-launcher.XXXXXX")
WORK=$(cd "$WORK" && pwd -P)
trap 'rm -rf "$WORK"' EXIT
export OPERANDI_CORE="$WORK/operandi.core"
export CL_SOURCE_REGISTRY="(:source-registry (:tree \"$WORKSPACE/\") (:exclude \"vendor\" \"deps\" \".claude\" \".git\") :inherit-configuration)"

fails=0
ok()   { printf '  ok   %s\n' "$1"; }
fail() { printf '  FAIL %s\n' "$1"; [ -n "${2:-}" ] && printf '%s\n' "$2" | sed 's/^/       /' | head -20; fails=$((fails+1)); }

# 1. build + --help
out=$(timeout "$LIMIT" "$ROOT/bin/operandi" --help 2>&1); rc=$?
if [ $rc = 124 ]; then fail "--help: no answer after ${LIMIT}s (the build or the start hung)"
elif [ $rc != 0 ]; then fail "--help exited $rc" "$(printf '%s\n' "$out" | grep -v '^;' | tail -20)"
elif ! printf '%s\n' "$out" | grep -q '^usage: operandi'; then fail "--help printed no usage" "$(printf '%s\n' "$out" | tail -10)"
else ok "the core builds, and --help from it prints the usage"; fi

[ -s "$OPERANDI_CORE" ] && ok "the core went to OPERANDI_CORE, not over the checkout's" \
                        || fail "no core at OPERANDI_CORE ($OPERANDI_CORE)"

# 2. a backend that is not there: port 9 on loopback, which nothing listens on
out=$(timeout 60 "$ROOT/bin/operandi" --local http://127.0.0.1:9 "say hi" 2>&1); rc=$?
if [ $rc = 124 ]; then fail "an unreachable backend hung instead of failing"
elif [ $rc = 2 ] && printf '%s\n' "$out" | grep -q 'cannot reach'; then ok "an unreachable backend is a message and exit 2"
else fail "an unreachable backend: exit $rc, not a clean refusal" "$(printf '%s\n' "$out" | grep -v '^;' | tail -15)"; fi
if printf '%s\n' "$out" | grep -q -E 'Backtrace|debugger invoked|Unhandled'; then
  fail "an unreachable backend printed a backtrace" "$(printf '%s\n' "$out" | grep -v '^;' | head -15)"
fi

[ "$fails" = 0 ] && echo "launcher: all checks passed" || { echo "launcher: $fails failure(s)"; exit 1; }
