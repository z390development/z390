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

set +e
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
