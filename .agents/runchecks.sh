#!/usr/bin/env bash
# Run every skill checks directory, then the selftest catalogs.
# Input is no arguments. Skill-check output is the runner's PASS and FAIL
# lines on stdout and stderr. Exit 0 when every skill checks directory
# passes and every selftest catalog fails as its expect.txt requires. A
# bad argument or a missing runner writes z390-runchecks: on stderr and
# exits 8. A selftest directory with no expect.txt is skipped. Selftest
# stdout and stderr are captured. A mismatch writes z390-runchecks: failed
# and that directory, then exits 8.
# It reads cases under this directory and writes temporary files for each
# selftest run. It does not change the caller's directory.
# It rejects arguments, runs each skill checks directory, then checks each
# selftest catalog.

set -e
# LC_ALL keeps the script's text comparisons in the C locale.
export LC_ALL=C

# Report an error and stop.
# Input is the message words in $*. Output is z390-runchecks: and that
# text on stderr, and exit 8. It has no side effects.
# It writes the line and exits.
fail() {
  printf '%s\n' "z390-runchecks: $*" >&2
  exit 8
}

if [ $# -ne 0 ]; then
  fail "unusable arguments: $1"
fi

# This script's directory, and the bash checks runner beside it.
root=$(CDPATH= cd -- "$(dirname "$0")" && pwd)
runner=$root/skills/checks/run.sh
if [ ! -f "$runner" ]; then
  fail "runner is missing: $runner"
fi

# Set when at least one skill checks directory has a cases file.
found=0
# Skill checks. found records that a cases file was seen. dir is the
# checks directory. A runner failure stops the script.
for dir in "$root"/skills/*/checks; do
  if [ ! -f "$dir/cases.txt" ]; then
    continue
  fi
  found=1
  bash "$runner" "$dir" || fail "failed $dir"
done

if [ "$found" -eq 0 ]; then
  fail "no checks in $root/skills"
fi

set +e
# Selftest catalogs. Each one must exit 8, and each remaining expect.txt
# line must occur in that run's stdout or stderr. Blank lines, # lines,
# and powershell-* lines are skipped. dir is the checks directory.
# out and err are its captured stdout and stderr. code is the runner's
# exit status. line, kind, and text are one expect.txt field. hay is the
# captured stream that field names.
for dir in "$root"/selftest/*/checks; do
  if [ ! -f "$dir/expect.txt" ]; then
    continue
  fi
  out=$(mktemp)
  err=$(mktemp)
  bash "$runner" "$dir" >"$out" 2>"$err"
  code=$?
  if [ "$code" -ne 8 ]; then
    rm -f "$out" "$err"
    fail "failed $dir"
  fi
  while IFS= read -r line || [ -n "$line" ]; do
    line=${line%$'\r'}
    case "$line" in
      ''|'#'*) continue ;;
      powershell-*) continue ;;
    esac
    kind=${line%%:*}
    text=${line#*:}
    text=${text# }
    case "$kind" in
      stderr|bash-stderr) hay=$(cat "$err") ;;
      stdout|bash-stdout) hay=$(cat "$out") ;;
      *)
        rm -f "$out" "$err"
        fail "failed $dir"
        ;;
    esac
    case "$hay" in
      *"$text"*) ;;
      *)
        rm -f "$out" "$err"
        fail "failed $dir"
        ;;
    esac
  done < "$dir/expect.txt"
  rm -f "$out" "$err"
done
set -e
exit 0
