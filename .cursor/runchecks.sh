#!/usr/bin/env bash
# Run every skill checks directory, one after another.

set -e
export LC_ALL=C

fail() {
  printf '%s\n' "z390-runchecks: $*" >&2
  exit 8
}

if [ $# -ne 0 ]; then
  fail "unusable arguments: $1"
fi

root=$(CDPATH= cd -- "$(dirname "$0")" && pwd)
runner=$root/skills/checks/run.sh
if [ ! -f "$runner" ]; then
  fail "runner is missing"
fi

found=0
for dir in "$root"/skills/*/checks; do
  if [ ! -f "$dir/cases.txt" ]; then
    continue
  fi
  found=1
  bash "$runner" "$dir" || fail "failed $dir"
done

if [ "$found" -eq 0 ]; then
  fail "no checks"
fi
exit 0
