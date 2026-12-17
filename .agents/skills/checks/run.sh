#!/usr/bin/env bash
# Run the bash flavour of one skill's regression cases.

if [ $# -ne 1 ] || [ ! -d "$1" ]; then
  printf '%s\n' 'z390-checks: usage: run.sh <checks-directory>' >&2
  exit 8
fi

checks=$(cd "$1" && pwd)
skill=$(cd "$checks/.." && pwd)
scripts=()
for candidate in "$skill"/scripts/*.sh; do
  if [ -f "$candidate" ]; then
    scripts+=("$candidate")
  fi
done
if [ "${#scripts[@]}" -eq 0 ]; then
  printf '%s\n' 'z390-checks: no bash script' >&2
  exit 8
fi

work=$(mktemp -d)
# A last command that returns success here drops a nonzero exit status.
trap 'status=$?; rm -rf "$work"; [ "$status" -eq 0 ]' EXIT
fails=0
seen=0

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

run_case() {
  seen=$((seen + 1))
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
  script=
  if [ -n "$script_name" ]; then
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
  if path_leaves "$name" \
    || { [ -n "$start_file" ] && path_leaves "$start_file"; } \
    || { [ -n "$stdin_file" ] && path_leaves "$stdin_file"; } \
    || { [ -n "$result_file" ] && path_leaves "$result_file"; } \
    || { [ -n "$diff_file" ] && path_leaves "$diff_file"; }; then
    printf 'FAIL %s path leaves the work directory\n' "$name" >&2
    fails=$((fails + 1))
    return
  fi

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

  stubdir=
  if [ "$gh_set" -eq 1 ]; then
    stubdir="$work/gh-$name"
    mkdir -p "$stubdir"
    cat > "$stubdir/gh" << 'EOF'
#!/bin/sh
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
  printf '%s\n' 'z390-checks: no cases' >&2
  exit 8
fi
if [ "$fails" -ne 0 ]; then
  exit 8
fi
exit 0
