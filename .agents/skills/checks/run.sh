#!/usr/bin/env bash
# Run the bash flavour of one skill's regression cases.
# Input is one argument, the checks directory. Output is PASS, FAIL, and
# SKIP lines, and exit 0 when every bash case passes. A bad argument, a
# missing script or cases file, or a failed case writes z390-checks: or
# FAIL on stderr and exits 8.
# It reads cases.txt and fixtures.txt, writes a temporary work directory,
# and removes that directory on exit. It does not change the caller's
# directory.
# It finds the skill's bash scripts, materializes fixture files, reads each
# case, and runs the ones that are not marked powershell. The case reader
# uses line, key, and val.

if [ $# -ne 1 ] || [ ! -d "$1" ]; then
  printf '%s\n' 'z390-checks: usage: run.sh <checks-directory>' >&2
  exit 8
fi

# The checks directory, the skill directory above it, and that skill's bash scripts.
checks=$(cd "$1" && pwd)
skill=$(cd "$checks/.." && pwd)
scripts=()
# candidate is one bash script path in the skill.
for candidate in "$skill"/scripts/*.sh; do
  if [ -f "$candidate" ]; then
    scripts+=("$candidate")
  fi
done
if [ "${#scripts[@]}" -eq 0 ]; then
  printf '%s\n' "z390-checks: no bash script in $skill/scripts" >&2
  exit 8
fi

# Temporary directory for stores, captures, and the gh stub. The exit trap removes it.
work=$(mktemp -d)
# Remove the work directory and keep the exit status.
# Input is none. Output is none. It removes work. It has no other side effects.
# status is the exit code the trap saves before it removes the work directory.
# A last command that returns success here drops a nonzero exit status.
# It saves the status, removes work, and returns that status.
trap 'status=$?; rm -rf "$work"; [ "$status" -eq 0 ]' EXIT
# How many cases failed, and how many cases were seen.
fails=0
seen=0

# Print one fixtures.txt section, without its marker line.
# Input is the section name in $1. It reads checks/fixtures.txt. Output is
# the section text on stdout and status 0, or status 1 when the section is
# absent. It reads fixtures.txt. It has no other side effects.
# Locals are want, line, and capturing. A section runs until the next marker.
section_body() {
  local want=$1 line capturing=0
  while IFS= read -r line || [ -n "$line" ]; do
    case "$line" in
      '!!!!!!!!!! '*)
        if [ "$capturing" -eq 1 ]; then
          return 0
        fi
        if [ "$line" = "!!!!!!!!!! $want" ]; then
          capturing=1
        fi
        ;;
      *)
        if [ "$capturing" -eq 1 ]; then
          printf '%s\n' "$line"
        fi
        ;;
    esac
  done < "$checks/fixtures.txt"
  if [ "$capturing" -eq 1 ]; then
    return 0
  fi
  return 1
}

# Report whether a path is absolute or contains a parent segment.
# Input is the path in $1. Output is status 0 when it leaves the work
# directory, and status 1 when it stays inside. It has no side effects.
# It matches a parent segment, a leading slash, a drive letter, or a
# leading backslash.
path_leaves() {
  case "$1" in
    ..|../*|*/..|*/../*|*\\..|*\\..\\*|*\\../*|..\\*)
      return 0
      ;;
    /*|[A-Za-z]:*|\\*)
      return 0
      ;;
  esac
  return 1
}

# Write each fixtures.txt section whose name contains a slash into a directory.
# Input is the root directory in $1. It reads checks/fixtures.txt. Output is
# none. It creates files under that root. A path that leaves the root writes
# z390-checks: on stderr and exits 8. It has no other side effects.
# Locals are root, line, id, and capturing. A section name without a slash
# is not a file.
materialize_tree() {
  local root=$1 line id capturing=0
  if [ ! -f "$checks/fixtures.txt" ]; then
    return 0
  fi
  while IFS= read -r line || [ -n "$line" ]; do
    case "$line" in
      '!!!!!!!!!! '*)
        capturing=0
        id=${line#!!!!!!!!!! }
        case "$id" in
          */*)
            if path_leaves "$id"; then
              printf '%s\n' "z390-checks: path leaves the work directory: $id" >&2
              exit 8
            fi
            mkdir -p "$root/$(dirname "$id")"
            : > "$root/$id"
            capturing=1
            ;;
        esac
        ;;
      *)
        if [ "$capturing" -eq 1 ]; then
          printf '%s\n' "$line" >> "$root/$id"
        fi
        ;;
    esac
  done < "$checks/fixtures.txt"
}

materialize_tree "$work"

# Clear the fields of the case being read.
# Input is none. Output is none. It sets name, args, exit_code, stdout_exact,
# stdout_set, stdout_contains, stdout_lacks, stderr_contains, stderr_lacks,
# stderr_prefix, filled, start, stdin_name, start_file, stdin_file,
# file_contains, file_lacks, body_name, file_result, result_file, flavour,
# readonly_file, gh_exit, gh_stdout, gh_stderr, gh_set, bad_field, script_name,
# and diff_file to empty or zero. It has no other side effects.
# The next case starts with no fields.
reset_case() {
  name=
  args=
  exit_code=
  stdout_exact=
  stdout_set=0
  stdout_contains=()
  stdout_lacks=()
  stderr_contains=
  stderr_lacks=()
  stderr_prefix=
  filled=0
  start=
  stdin_name=
  start_file=
  stdin_file=
  file_contains=()
  file_lacks=()
  body_name=
  file_result=
  result_file=
  flavour=
  readonly_file=0
  gh_exit=
  gh_stdout=
  gh_stderr=
  gh_set=0
  bad_field=
  script_name=
  diff_file=
}

# Run one case and print PASS, FAIL, or SKIP.
# Input is none. It reads the case fields set by the case reader, scripts,
# checks, and work. Output is one PASS, FAIL, or SKIP line. It increments
# seen, and increments fails when the case fails. It writes files under work
# and may change the store file's write permission. The names script, base,
# dest, saved, stubdir, child_path, arg_array, cmd, body_path, out, err,
# feed, rc, mismatch, actual_out, actual_err, hello_text, needle, and
# store_text are assigned here and remain after the routine ends.
# It skips a powershell case, chooses the script, prepares the store and the
# gh stub, runs the script, and compares the result.
run_case() {
  seen=$((seen + 1))
  # Skip the other flavour, and reject a bad field or a missing or non-numeric exit.
  if [ "$flavour" = "powershell" ]; then
    printf 'SKIP %s\n' "$name"
    return
  fi
  if [ -n "$bad_field" ]; then
    printf 'FAIL %s unknown field %s\n' "$name" "$bad_field" >&2
    fails=$((fails + 1))
    return
  fi
  if [ -z "$exit_code" ]; then
    printf 'FAIL %s missing exit\n' "$name" >&2
    fails=$((fails + 1))
    return
  fi
  case "$exit_code" in
    *[!0-9]*)
      printf 'FAIL %s exit not numeric\n' "$name" >&2
      fails=$((fails + 1))
      return
      ;;
  esac
  # Choose the named script, or the only script when the case names none.
  script=
  if [ -n "$script_name" ]; then
    # candidate is one bash script path in the skill.
    for candidate in "${scripts[@]}"; do
      if [ "$(basename "$candidate" .sh)" = "$script_name" ]; then
        script=$candidate
      fi
    done
    if [ -z "$script" ]; then
      printf 'FAIL %s script not found\n' "$name" >&2
      fails=$((fails + 1))
      return
    fi
  elif [ "${#scripts[@]}" -eq 1 ]; then
    script=${scripts[0]}
  else
    printf 'FAIL %s script is required\n' "$name" >&2
    fails=$((fails + 1))
    return
  fi
  base=$(basename "$script" .sh)
  # Reject a path that leaves the work directory.
  if path_leaves "$name" \
    || { [ -n "$start_file" ] && path_leaves "$start_file"; } \
    || { [ -n "$stdin_file" ] && path_leaves "$stdin_file"; } \
    || { [ -n "$result_file" ] && path_leaves "$result_file"; } \
    || { [ -n "$diff_file" ] && path_leaves "$diff_file"; }; then
    printf 'FAIL %s path leaves the work directory\n' "$name" >&2
    fails=$((fails + 1))
    return
  fi

  # Prepare the store from a fixture section or a start file, and keep a copy.
  dest="$work/${name}.json"
  rm -f "$dest"
  if [ -n "$start" ]; then
    section_body "$start" >"$dest" || {
      printf 'FAIL %s missing section %s\n' "$name" "$start" >&2
      fails=$((fails + 1))
      return
    }
  elif [ -n "$start_file" ]; then
    if [ ! -f "$checks/files/$start_file" ]; then
      printf 'FAIL %s missing section %s\n' "$name" "$start_file" >&2
      fails=$((fails + 1))
      return
    fi
    cp "$checks/files/$start_file" "$dest"
  fi
  if [ "$readonly_file" -eq 1 ] && [ -f "$dest" ]; then
    chmod a-w "$dest"
  fi
  saved="$work/${name}.before"
  if [ -f "$dest" ]; then
    cp "$dest" "$saved"
  fi

  # Write the gh stub when the case sets gh output, gh error text, or a gh exit.
  stubdir=
  if [ "$gh_set" -eq 1 ]; then
    stubdir="$work/gh-$name"
    mkdir -p "$stubdir"
    cat > "$stubdir/gh" << 'EOF'
#!/bin/sh
# Write the prepared gh stdout and stderr, then exit with the prepared code.
# Input is none. Output is the text of out on stdout and the text of err on
# stderr. It reads out, err, and code beside this script. It has no other
# side effects.
# dir is this script's directory. code is the prepared exit code.
# It prints out and err, then exits with code, or with 1 when code is not numeric.
dir=$(dirname "$0")
cat "$dir/out"
cat "$dir/err" >&2
code=$(cat "$dir/code")
case "$code" in
  ''|*[!0-9]*) exit 1 ;;
esac
exit "$code"
EOF
    chmod +x "$stubdir/gh"
    printf '%s\n' "$gh_stdout" > "$stubdir/out"
    printf '%s\n' "$gh_stderr" > "$stubdir/err"
    if [ -n "$gh_exit" ]; then
      printf '%s\n' "$gh_exit" > "$stubdir/code"
    else
      printf '%s\n' 0 > "$stubdir/code"
    fi
  fi
  child_path=$PATH
  if [ -n "$stubdir" ]; then
    child_path="$stubdir:$PATH"
  fi

  # Build the command from the case arguments, the body file, the store, and the diff.
  arg_array=()
  if [ -n "$args" ]; then
    # Arguments in these cases do not contain spaces.
    read -r -a arg_array <<< "$args"
  fi
  cmd=("$script" "${arg_array[@]}")
  if [ -n "$body_name" ]; then
    body_path="$work/${name}.body"
    section_body "$body_name" >"$body_path" || {
      printf 'FAIL %s missing section %s\n' "$name" "$body_name" >&2
      fails=$((fails + 1))
      return
    }
    cmd+=(--body-file "$body_path")
  fi
  if [ "$base" = "z390-config" ]; then
    cmd+=(--file "$dest")
  fi
  if [ -n "$diff_file" ]; then
    if [ ! -f "$work/files/$diff_file" ]; then
      printf 'FAIL %s missing section %s\n' "$name" "files/$diff_file" >&2
      fails=$((fails + 1))
      return
    fi
    cmd+=(--diff-file "$work/files/$diff_file")
  fi
  out="$work/${name}.out"
  err="$work/${name}.err"
  feed=
  if [ -n "$stdin_name" ]; then
    feed="$work/${name}.stdin"
    section_body "$stdin_name" >"$feed" || {
      printf 'FAIL %s missing section %s\n' "$name" "$stdin_name" >&2
      fails=$((fails + 1))
      return
    }
  elif [ -n "$stdin_file" ]; then
    if [ ! -f "$checks/files/$stdin_file" ]; then
      printf 'FAIL %s missing section %s\n' "$name" "$stdin_file" >&2
      fails=$((fails + 1))
      return
    fi
    feed="$checks/files/$stdin_file"
  fi
  # Run the script. A diff-file case runs in the work directory. Then restore write permission.
  if [ -n "$diff_file" ]; then
    if [ -n "$feed" ]; then
      ( cd "$work" && PATH="$child_path" "${cmd[@]}" ) < "$feed" >"$out" 2>"$err"
    else
      ( cd "$work" && PATH="$child_path" "${cmd[@]}" ) >"$out" 2>"$err"
    fi
  elif [ -n "$feed" ]; then
    PATH="$child_path" "${cmd[@]}" < "$feed" >"$out" 2>"$err"
  else
    PATH="$child_path" "${cmd[@]}" >"$out" 2>"$err"
  fi
  rc=$?
  if [ "$readonly_file" -eq 1 ] && [ -f "$dest" ]; then
    chmod u+w "$dest"
  fi

  # Compare the exit, the streams, and the store, then print PASS or FAIL.
  mismatch=
  if [ "$rc" -ne "$exit_code" ]; then
    mismatch="exit $rc expected $exit_code"
  fi
  actual_out=$(cat "$out")
  actual_err=$(cat "$err")
  if [ "$stdout_set" -eq 1 ] && [ "$actual_out" != "$stdout_exact" ]; then
    mismatch="$mismatch stdout [$actual_out]"
  fi
  for needle in "${stdout_contains[@]}"; do
    case "$actual_out" in
      *"$needle"*) ;;
      *) mismatch="$mismatch stdout-contains" ;;
    esac
  done
  for needle in "${stdout_lacks[@]}"; do
    case "$actual_out" in
      *"$needle"*) mismatch="$mismatch stdout-lacks" ;;
    esac
  done
  for needle in "${stderr_lacks[@]}"; do
    case "$actual_err" in
      *"$needle"*) mismatch="$mismatch stderr-lacks" ;;
    esac
  done
  if [ -n "$stderr_contains" ]; then
    case "$actual_err" in
      *"$stderr_contains"*) ;;
      *) mismatch="$mismatch stderr [$actual_err]" ;;
    esac
  fi
  if [ -n "$stderr_prefix" ]; then
    case "$actual_err" in
      "$stderr_prefix"*) ;;
      *) mismatch="$mismatch stderr-prefix [$actual_err]" ;;
    esac
  fi
  if [ "$file_result" = "unchanged" ]; then
    if [ ! -f "$dest" ] || [ ! -f "$saved" ] || ! cmp -s "$saved" "$dest"; then
      mismatch="$mismatch file-changed"
    fi
  elif [ "$file_result" = "absent" ]; then
    if [ -e "$dest" ]; then
      mismatch="$mismatch file-created"
    fi
  elif [ "$file_result" = "hello" ]; then
    hello_text=$(cat "$dest" 2>/dev/null || true)
    needle='"hello"'
    case "$hello_text" in
      *"$needle"*) ;;
      *) mismatch="$mismatch value" ;;
    esac
  elif [ "$file_result" = "saved" ]; then
    if [ -z "$result_file" ] || [ ! -f "$dest" ] || ! cmp -s "$checks/files/$result_file" "$dest"; then
      mismatch="$mismatch saved"
    fi
  elif [ -n "$file_result" ]; then
    mismatch="$mismatch file-result"
  fi
  store_text=$(cat "$dest" 2>/dev/null || true)
  for needle in "${file_contains[@]}"; do
    case "$store_text" in
      *"$needle"*) ;;
      *) mismatch="$mismatch file-contains" ;;
    esac
  done
  for needle in "${file_lacks[@]}"; do
    case "$store_text" in
      *"$needle"*) mismatch="$mismatch file-lacks" ;;
    esac
  done

  if [ -n "$mismatch" ]; then
    printf 'FAIL %s %s\n' "$name" "$mismatch" >&2
    fails=$((fails + 1))
  else
    printf 'PASS %s\n' "$name"
  fi
}

# Read each cases.txt line, strip one trailing CR, and run the case when the next case starts or the file ends.
if [ ! -f "$checks/cases.txt" ]; then
  printf '%s\n' "z390-checks: no cases in $checks" >&2
  exit 8
fi
reset_case
while IFS= read -r line || [ -n "$line" ]; do
  line=${line%$'\r'}
  case "$line" in
    ''|'#'*)
      if [ -n "$name" ]; then
        run_case
      elif [ "$filled" -eq 1 ]; then
        printf '%s\n' 'z390-checks: case missing name' >&2
        exit 8
      fi
      reset_case
      continue
      ;;
  esac
  key=${line%%:*}
  val=${line#*:}
  val=${val# }
  case "$key" in
    name) name=$val; filled=1 ;;
    args) args=$val; filled=1 ;;
    exit) exit_code=$val; filled=1 ;;
    stdout) stdout_exact=$val; stdout_set=1; filled=1 ;;
    stdout-contains) stdout_contains+=("$val"); filled=1 ;;
    stdout-lacks) stdout_lacks+=("$val"); filled=1 ;;
    stderr-lacks) stderr_lacks+=("$val"); filled=1 ;;
    stderr-contains) stderr_contains=$val ;;
    stderr-prefix) stderr_prefix=$val ;;
    start) start=$val ;;
    stdin) stdin_name=$val ;;
    start-file) start_file=$val ;;
    stdin-file) stdin_file=$val ;;
    file-contains) file_contains+=("$val") ;;
    file-lacks) file_lacks+=("$val") ;;
    body) body_name=$val ;;
    file) file_result=$val ;;
    result) result_file=$val ;;
    flavour) flavour=$val ;;
    readonly) [ "$val" = "yes" ] && readonly_file=1 ;;
    gh-exit) gh_exit=$val; gh_set=1 ;;
    gh-stdout) gh_stdout=$val; gh_set=1 ;;
    gh-stderr) gh_stderr=$val; gh_set=1 ;;
    script) script_name=$val ;;
    diff-file) diff_file=$val ;;
    *)
      bad_field=$key
      ;;
  esac
  filled=1
done < "$checks/cases.txt"
if [ -n "$name" ]; then
  run_case
elif [ "$filled" -eq 1 ]; then
  printf '%s\n' 'z390-checks: case missing name' >&2
  exit 8
fi

if [ "$seen" -eq 0 ]; then
  printf '%s\n' "z390-checks: no cases in $checks" >&2
  exit 8
fi
if [ "$fails" -ne 0 ]; then
  exit 8
fi
exit 0
