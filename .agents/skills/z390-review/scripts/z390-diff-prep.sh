#!/usr/bin/env bash
# Print each bash function, PowerShell function, or Java method a diff
# adds or alters, and each added hunk of every other changed file.
# Paths in the diff are relative to the caller's working directory.

fail() {
  printf '%s\n' "z390-diff-prep: $*" >&2
  exit 8
}

diff_file=

while [ $# -gt 0 ]; do
  case "$1" in
    --diff-file)
      if [ $# -lt 2 ] || [ -z "$2" ]; then
        fail "unusable arguments: --diff-file needs a value"
      fi
      if [ -n "$diff_file" ]; then
        fail "unusable arguments: --diff-file"
      fi
      diff_file=$2
      shift 2
      ;;
    *)
      fail "unusable arguments: $1"
      ;;
  esac
done

if [ -z "$diff_file" ]; then
  fail "--diff-file is required"
fi
if [ ! -f "$diff_file" ] || [ ! -r "$diff_file" ]; then
  fail "diff file cannot be read"
fi

file_path=()
hunk_slot=()
hunk_start=()
hunk_count=()
add_slot=()
add_hunk=()
add_line=()
add_text=()
del_slot=()
del_line=()

drop_path() {
  local base
  base=${1##*/}
  case "$base" in
    cases.txt|fixtures.txt|*.binary.*|*.md) return 0 ;;
  esac
  return 1
}

leaves_work() {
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

classify() {
  local path=$1 base
  base=${path##*/}
  case "$base" in
    *.java) printf '%s\n' java; return ;;
    *.ps1) printf '%s\n' powershell; return ;;
    *.sh) printf '%s\n' bash; return ;;
  esac
  case "$path" in
    bash/*|*/bash/*) printf '%s\n' bash; return ;;
  esac
  printf '%s\n' hunk
}

parse_diff() {
  local line path hdr plus start count slot=-1 in_hunk=0 new_line=0 current_hunk=-1
  while IFS= read -r line || [ -n "$line" ]; do
    line=${line%$'\r'}
    case "$line" in
      'diff --git '*)
        slot=-1
        in_hunk=0
        current_hunk=-1
        ;;
      '+++ '*)
        if [ "$in_hunk" -eq 1 ]; then
          if [ "$current_hunk" -ge 0 ]; then
            add_slot+=("$slot")
            add_hunk+=("$current_hunk")
            add_line+=("$new_line")
            add_text+=("${line#+}")
            new_line=$((new_line + 1))
          fi
        else
          path=${line#+++ }
          path=${path%%$'\t'*}
          if [ "$path" = "/dev/null" ]; then
            slot=-1
            in_hunk=0
            continue
          fi
          case "$path" in
            b/*) path=${path#b/} ;;
          esac
          if drop_path "$path"; then
            slot=-1
            in_hunk=0
            continue
          fi
          file_path+=("$path")
          slot=$((${#file_path[@]} - 1))
          in_hunk=0
          current_hunk=-1
        fi
        ;;
      '@@ '*)
        if [ "$slot" -lt 0 ]; then
          continue
        fi
        hdr=${line#@@ }
        hdr=${hdr%% @@*}
        case "$hdr" in
          *+*) ;;
          *) continue ;;
        esac
        plus=${hdr#*+}
        start=${plus%%,*}
        if [ "$plus" = "$start" ]; then
          count=1
        else
          count=${plus#*,}
        fi
        case "$start" in
          ''|*[!0-9]*)
            in_hunk=0
            current_hunk=-1
            continue
            ;;
        esac
        case "$count" in
          ''|*[!0-9]*)
            in_hunk=0
            current_hunk=-1
            continue
            ;;
        esac
        hunk_slot+=("$slot")
        hunk_start+=("$start")
        hunk_count+=("$count")
        current_hunk=$((${#hunk_slot[@]} - 1))
        new_line=$start
        in_hunk=1
        ;;
      '+'* )
        if [ "$in_hunk" -ne 1 ] || [ "$current_hunk" -lt 0 ]; then
          continue
        fi
        add_slot+=("$slot")
        add_hunk+=("$current_hunk")
        add_line+=("$new_line")
        add_text+=("${line#+}")
        new_line=$((new_line + 1))
        ;;
      '-'*)
        if [ "$in_hunk" -ne 1 ] || [ "$current_hunk" -lt 0 ]; then
          continue
        fi
        del_slot+=("$slot")
        del_line+=("$new_line")
        ;;
      '\'*)
        ;;
      '')
        ;;
      *)
        if [ "$in_hunk" -eq 1 ]; then
          new_line=$((new_line + 1))
        fi
        ;;
    esac
  done < "$diff_file"
}

trim() {
  local t=$1
  t=${t#"${t%%[![:space:]]*}"}
  t=${t%"${t##*[![:space:]]}"}
  printf '%s\n' "$t"
}

java_name() {
  local t=$1 code before name rest i len ch depth close after
  case "$t" in
    ''|'//'*) return 1 ;;
    @*) return 1 ;;
    *'('*) ;;
    *) return 1 ;;
  esac
  code=${t%%\{*}
  code=${code%"${code##*[![:space:]]}"}
  case "$code" in
    *';') return 1 ;;
  esac
  before=${code%%\(*}
  before=${before%"${before##*[![:space:]]}"}
  name=${before##* }
  name=${name##*.}
  case "$name" in
    ''|if|for|while|switch|catch|else|try|return|new|do|synchronized|throw) return 1 ;;
    [A-Za-z_]*) ;;
    *) return 1 ;;
  esac
  case "$name" in
    *[!A-Za-z0-9_]*) return 1 ;;
  esac
  rest=${code#*\(}
  depth=1
  close=-1
  i=0
  len=${#rest}
  while [ "$i" -lt "$len" ]; do
    ch=${rest:$i:1}
    if [ "$ch" = "(" ]; then
      depth=$((depth + 1))
    elif [ "$ch" = ")" ]; then
      depth=$((depth - 1))
      if [ "$depth" -eq 0 ]; then
        close=$i
        break
      fi
    fi
    i=$((i + 1))
  done
  if [ "$close" -ge 0 ]; then
    after=${rest:$((close + 1))}
    after=${after#"${after%%[![:space:]]*}"}
    case "$after" in
      ''|'{'*) ;;
      throws) ;;
      throws[!A-Za-z0-9_]*) ;;
      *) return 1 ;;
    esac
  fi
  printf '%s\n' "$name"
}

bash_name() {
  local t=$1
  if [[ "$t" =~ ^function[[:space:]]+([A-Za-z_][A-Za-z0-9_]*) ]]; then
    printf '%s\n' "${BASH_REMATCH[1]}"
    return 0
  fi
  if [[ "$t" =~ ^([A-Za-z_][A-Za-z0-9_]*)[[:space:]]*\(\) ]]; then
    printf '%s\n' "${BASH_REMATCH[1]}"
    return 0
  fi
  return 1
}

ps_name() {
  local t=$1
  if [[ "$t" =~ ^function[[:space:]]+([A-Za-z_][A-Za-z0-9_-]*) ]]; then
    printf '%s\n' "${BASH_REMATCH[1]}"
    return 0
  fi
  return 1
}

routine_name() {
  local lang=$1 t
  t=$(trim "$2")
  case "$lang" in
    java) java_name "$t" ;;
    bash) bash_name "$t" ;;
    powershell) ps_name "$t" ;;
    *) return 1 ;;
  esac
}

read_lines() {
  local row
  lines=()
  while IFS= read -r row || [ -n "$row" ]; do
    row=${row%$'\r'}
    lines+=("$row")
  done < "$1"
}

brace_span() {
  local start=$1 lang=$2
  local i n=${#lines[@]} p len depth=0 seen=0 in_block=0 in_str=0 esc=0
  local s ch next quote=
  i=$start
  while [ "$i" -lt "$n" ]; do
    s=${lines[$i]}
    p=0
    len=${#s}
    while [ "$p" -lt "$len" ]; do
      ch=${s:$p:1}
      if [ "$esc" -eq 1 ]; then
        esc=0
        p=$((p + 1))
        continue
      fi
      if [ "$in_str" -eq 1 ]; then
        if [ "$ch" = "\\" ]; then
          esc=1
        elif [ "$ch" = "$quote" ]; then
          in_str=0
        fi
        p=$((p + 1))
        continue
      fi
      if [ "$in_block" -eq 1 ]; then
        if [ "$ch" = "*" ] && [ $((p + 1)) -lt "$len" ]; then
          next=${s:$((p + 1)):1}
          if [ "$next" = "/" ]; then
            in_block=0
            p=$((p + 2))
            continue
          fi
        fi
        p=$((p + 1))
        continue
      fi
      if [ "$lang" = "java" ]; then
        if [ "$ch" = "/" ] && [ $((p + 1)) -lt "$len" ]; then
          next=${s:$((p + 1)):1}
          if [ "$next" = "/" ]; then
            break
          fi
          if [ "$next" = "*" ]; then
            in_block=1
            p=$((p + 2))
            continue
          fi
        fi
      elif [ "$ch" = "#" ]; then
        break
      fi
      if [ "$ch" = '"' ] || [ "$ch" = "'" ]; then
        in_str=1
        quote=$ch
        p=$((p + 1))
        continue
      fi
      if [ "$ch" = "{" ]; then
        depth=$((depth + 1))
        seen=1
      elif [ "$ch" = "}" ]; then
        if [ "$depth" -gt 0 ]; then
          depth=$((depth - 1))
        fi
        if [ "$seen" -eq 1 ] && [ "$depth" -eq 0 ]; then
          printf '%s %s\n' "$((i + 1))" 1
          return 0
        fi
      fi
      p=$((p + 1))
    done
    i=$((i + 1))
  done
  if [ "$seen" -eq 1 ]; then
    printf '%s %s\n' "$n" 1
  else
    printf '%s %s\n' 0 0
  fi
}

range_hits() {
  local s=$1 e=$2 i line
  i=0
  while [ "$i" -lt "${#add_line[@]}" ]; do
    if [ "${add_slot[$i]}" -eq "$slot" ]; then
      line=${add_line[$i]}
      if [ "$line" -ge "$s" ] && [ "$line" -le "$e" ]; then
        return 0
      fi
    fi
    i=$((i + 1))
  done
  i=0
  while [ "$i" -lt "${#del_line[@]}" ]; do
    if [ "${del_slot[$i]}" -eq "$slot" ]; then
      line=${del_line[$i]}
      if [ "$line" -ge "$s" ] && [ "$line" -le "$e" ]; then
        return 0
      fi
    fi
    i=$((i + 1))
  done
  return 1
}

write_rows() {
  local dest=$1 row
  shift
  : >"$dest"
  for row in "$@"; do
    printf '%s\n' "$row" >>"$dest"
  done
}

emit_body() {
  local path=$1 line=$2 kind=$3 name=$4 body=$5 row
  printf 'file: %s\n' "$path"
  printf 'line: %s\n' "$line"
  printf 'kind: %s\n' "$kind"
  printf 'name: %s\n' "$name"
  if [ -s "$body" ]; then
    while IFS= read -r row || [ -n "$row" ]; do
      printf '%s\n' "$row"
    done <"$body"
  fi
  printf '%s\n' '---'
}

emit_parsed() {
  local slot=$1 path=$2 lang=$3
  local -a lines=()
  local -a span_start=() span_end=() span_braced=() span_name=() span_next=()
  local -a emit_line=() emit_kind=() emit_name=() emit_body=()
  local -a emit_start=() emit_end=() emit_braced=() emit_next=()
  local -a hunk_line=() hunk_body=()
  local i nlines name span end braced ln j h a
  local -a rows=()
  local covered s e next first dest kind_word

  if leaves_work "$path"; then
    fail "path leaves the working directory: $path"
  fi
  if [ ! -f "$path" ] || [ ! -r "$path" ]; then
    fail "cannot read $path"
  fi
  read_lines "$path"
  nlines=${#lines[@]}
  i=0
  while [ "$i" -lt "$nlines" ]; do
    ln=$((i + 1))
    covered=0
    j=0
    while [ "$j" -lt "${#span_start[@]}" ]; do
      if [ "${span_braced[$j]}" -eq 1 ] && [ "$ln" -gt "${span_start[$j]}" ] && [ "$ln" -le "${span_end[$j]}" ]; then
        covered=1
      fi
      j=$((j + 1))
    done
    if [ "$covered" -eq 0 ]; then
      name=$(routine_name "$lang" "${lines[$i]}") || true
      if [ -n "$name" ]; then
        span=$(brace_span "$i" "$lang")
        end=${span%% *}
        braced=${span##* }
        span_start+=("$ln")
        span_name+=("$name")
        span_end+=("$end")
        span_braced+=("$braced")
      fi
    fi
    i=$((i + 1))
  done

  i=0
  while [ "$i" -lt "${#span_start[@]}" ]; do
    if [ $((i + 1)) -lt "${#span_start[@]}" ]; then
      span_next+=("${span_start[$((i + 1))]}")
    else
      span_next+=("$((nlines + 1))")
    fi
    i=$((i + 1))
  done

  if [ "$lang" = "java" ]; then
    kind_word=method
  else
    kind_word=function
  fi

  i=0
  while [ "$i" -lt "${#span_start[@]}" ]; do
    s=${span_start[$i]}
    next=${span_next[$i]}
    rows=()
    if [ "${span_braced[$i]}" -eq 1 ]; then
      e=${span_end[$i]}
      if range_hits "$s" "$e"; then
        j=$s
        while [ "$j" -le "$e" ]; do
          rows+=("${lines[$((j - 1))]}")
          j=$((j + 1))
        done
        dest="$work/s${slot}r${i}"
        write_rows "$dest" "${rows[@]}"
        emit_line+=("$s")
        emit_kind+=("$kind_word")
        emit_name+=("${span_name[$i]}")
        emit_body+=("$dest")
        emit_start+=("$s")
        emit_end+=("$e")
        emit_braced+=("1")
        emit_next+=("$next")
      fi
    else
      a=0
      while [ "$a" -lt "${#add_slot[@]}" ]; do
        if [ "${add_slot[$a]}" -eq "$slot" ]; then
          ln=${add_line[$a]}
          if [ "$ln" -ge "$s" ] && [ "$ln" -lt "$next" ]; then
            rows+=("${add_text[$a]}")
          fi
        fi
        a=$((a + 1))
      done
      if [ "${#rows[@]}" -eq 0 ]; then
        e=$((next - 1))
        if [ "$e" -lt "$s" ]; then
          e=$s
        fi
        if range_hits "$s" "$e"; then
          rows+=("${lines[$((s - 1))]}")
        fi
      fi
      if [ "${#rows[@]}" -gt 0 ]; then
        dest="$work/s${slot}r${i}"
        write_rows "$dest" "${rows[@]}"
        emit_line+=("$s")
        emit_kind+=("$kind_word")
        emit_name+=("${span_name[$i]}")
        emit_body+=("$dest")
        emit_start+=("$s")
        emit_end+=("0")
        emit_braced+=("0")
        emit_next+=("$next")
      fi
    fi
    i=$((i + 1))
  done

  h=0
  while [ "$h" -lt "${#hunk_slot[@]}" ]; do
    if [ "${hunk_slot[$h]}" -eq "$slot" ]; then
      rows=()
      first=
      a=0
      while [ "$a" -lt "${#add_slot[@]}" ]; do
        if [ "${add_hunk[$a]}" -eq "$h" ]; then
          ln=${add_line[$a]}
          covered=0
          j=0
          while [ "$j" -lt "${#emit_start[@]}" ]; do
            if [ "${emit_braced[$j]}" -eq 1 ]; then
              if [ "$ln" -ge "${emit_start[$j]}" ] && [ "$ln" -le "${emit_end[$j]}" ]; then
                covered=1
              fi
            elif [ "$ln" -ge "${emit_start[$j]}" ] && [ "$ln" -lt "${emit_next[$j]}" ]; then
              covered=1
            fi
            j=$((j + 1))
          done
          if [ "$covered" -eq 0 ]; then
            if [ -z "$first" ]; then
              first=$ln
            fi
            rows+=("${add_text[$a]}")
          fi
        fi
        a=$((a + 1))
      done
      if [ "${#rows[@]}" -gt 0 ]; then
        dest="$work/s${slot}h${h}"
        write_rows "$dest" "${rows[@]}"
        hunk_line+=("$first")
        hunk_body+=("$dest")
      fi
    fi
    h=$((h + 1))
  done

  i=0
  h=0
  while [ "$i" -lt "${#emit_line[@]}" ] || [ "$h" -lt "${#hunk_line[@]}" ]; do
    if [ "$i" -ge "${#emit_line[@]}" ] || { [ "$h" -lt "${#hunk_line[@]}" ] && [ "${hunk_line[$h]}" -lt "${emit_line[$i]}" ]; }; then
      emit_body "$path" "${hunk_line[$h]}" hunk "" "${hunk_body[$h]}"
      h=$((h + 1))
    else
      emit_body "$path" "${emit_line[$i]}" "${emit_kind[$i]}" "${emit_name[$i]}" "${emit_body[$i]}"
      i=$((i + 1))
    fi
  done
}

emit_hunks() {
  local slot=$1 path=$2 h a first dest
  local -a rows=()
  h=0
  while [ "$h" -lt "${#hunk_slot[@]}" ]; do
    if [ "${hunk_slot[$h]}" -eq "$slot" ]; then
      rows=()
      first=
      a=0
      while [ "$a" -lt "${#add_slot[@]}" ]; do
        if [ "${add_hunk[$a]}" -eq "$h" ]; then
          if [ -z "$first" ]; then
            first=${add_line[$a]}
          fi
          rows+=("${add_text[$a]}")
        fi
        a=$((a + 1))
      done
      if [ "${#rows[@]}" -gt 0 ]; then
        dest="$work/s${slot}h${h}"
        write_rows "$dest" "${rows[@]}"
        emit_body "$path" "$first" hunk "" "$dest"
      fi
    fi
    h=$((h + 1))
  done
}

work=$(mktemp -d) || fail "cannot make a work directory"
trap 'rm -rf "$work"' EXIT

parse_diff

slot_i=0
while [ "$slot_i" -lt "${#file_path[@]}" ]; do
  kind=$(classify "${file_path[$slot_i]}")
  if [ "$kind" = "hunk" ]; then
    emit_hunks "$slot_i" "${file_path[$slot_i]}"
  else
    emit_parsed "$slot_i" "${file_path[$slot_i]}" "$kind"
  fi
  slot_i=$((slot_i + 1))
done

exit 0
