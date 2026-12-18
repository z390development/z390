#!/usr/bin/env bash
# Print each bash function, PowerShell function, or Java method a diff
# adds or alters, and each added hunk of every other changed file.
# Paths in the diff are relative to the caller's working directory.
# Input is --diff-file PATH. Output is one block per routine or hunk on
# stdout, each ending with ---, and exit 0. A bad argument, an unreadable
# diff or source file, or a leaving path on a parsed file or a hunk file
# writes z390-diff-prep: on stderr and exits 8.
# It reads the diff and the source files named in it, and it writes temporary
# files under a work directory that it removes on exit. It does not change
# the caller's directory.
# It records each changed file and its added and deleted lines, then prints
# the touched routines of a bash, PowerShell, or Java file, or the added
# lines of any other file.

# Report an error and stop.
# Input is the message words in $*. Output is z390-diff-prep: and that text
# on stderr, and exit 8. It has no side effects.
# It writes the line and exits.
fail() {
  printf '%s\n' "z390-diff-prep: $*" >&2
  exit 8
}

# Path of the unified diff to read.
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

# One entry per changed file that is not dropped.
file_path=()
# One entry per hunk: the file slot, the new-file start line, and the new-file line count.
hunk_slot=()
hunk_start=()
hunk_count=()
# One entry per added line: the file slot, the hunk index, the new-file line, and the text.
add_slot=()
add_hunk=()
add_line=()
add_text=()
# One entry per deleted line: the file slot and the new-file line it occupied.
del_slot=()
del_line=()

# Report whether a diff path is left out of the report.
# Input is the path in $1. Output is status 0 for cases.txt, fixtures.txt,
# a name containing .binary., or a name ending in .md, and status 1
# otherwise. It has no side effects.
# Local base is the file name. It matches that name.
drop_path() {
  local base
  base=${1##*/}
  case "$base" in
    cases.txt|fixtures.txt|*.binary.*|*.md) return 0 ;;
  esac
  return 1
}

# Report whether a path is absolute or contains a parent segment.
# Input is the path in $1. Output is status 0 when it leaves the working
# directory, and status 1 when it stays inside. It has no side effects.
# It matches a parent segment, a leading slash, a drive letter, or a
# leading backslash.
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

# Classify a path as java, powershell, bash, or hunk.
# Input is the path in $1. Output is that word on stdout. It has no side
# effects.
# Locals are path and base. A .java, .ps1, or .sh name selects the language.
# A path under bash/ is bash. Anything else is hunk.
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

# Record the changed files and their added and deleted lines.
# Input is none. It reads diff_file. Output is none. It appends to
# file_path, the hunk arrays, and the added and deleted arrays. It has no
# other side effects.
# Locals are line, path, hdr, plus, start, count, slot, in_hunk, new_line,
# and current_hunk. slot is the current file, or -1 when the file is dropped.
# A diff header resets the file. A +++ line opens a file or continues a hunk.
# A hunk header records the new-file range. Added, deleted, and context lines
# advance the new-file line number.
parse_diff() {
  local line path hdr plus start count slot=-1 in_hunk=0 new_line=0 current_hunk=-1
  while IFS= read -r line || [ -n "$line" ]; do
    line=${line%$'\r'}
    case "$line" in
      # A new file header clears the file and the hunk until a +++ line names one.
      'diff --git '*)
        slot=-1
        in_hunk=0
        current_hunk=-1
        ;;
      # Inside a hunk this is an added line. Outside a hunk it names the new file, after the b/ prefix.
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
      # Record the new-file start and count, and start numbering added lines at that start.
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
      # An added line is stored and advances the new-file line. A deleted line is stored and does not.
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

# Remove leading and trailing whitespace from one line.
# Input is the line in $1. Output is the trimmed line on stdout, with a
# line ending. It has no side effects.
# Local t is the line. It strips both ends.
trim() {
  local t=$1
  t=${t#"${t%%[![:space:]]*}"}
  t=${t%"${t##*[![:space:]]}"}
  printf '%s\n' "$t"
}

# Take a Java method name from one source line.
# Input is the line in $1. Output is the name on stdout and status 0, or
# status 1 when the line is not a method declaration. It has no side effects.
# Locals are t, code, before, name, rest, i, len, ch, depth, close, after,
# and first.
# It rejects a line that is not a declaration, including a line whose first
# word is new and a line whose name is Copyright and whose parentheses
# contain only C, takes the name before the parenthesis, and accepts that name
# when the text after the matching parenthesis is empty, starts with a brace,
# or is the word throws. A line that opens ( and does not close it still
# yields the name.
java_name() {
  local t=$1 code before name rest i len ch depth close after first
  # Reject a blank line, a line comment, an annotation, a line with no parenthesis, a statement, or a new expression.
  case "$t" in
    ''|'//'*) return 1 ;;
    @*) return 1 ;;
    *'('*) ;;
    *) return 1 ;;
  esac
  first=${t%% *}
  first=${first%%(*}
  if [ "$first" = "new" ]; then
    return 1
  fi
  code=${t%%\{*}
  code=${code%"${code##*[![:space:]]}"}
  case "$code" in
    *';') return 1 ;;
  esac
  # The name is the last word before the parenthesis, without a qualifier.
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
  # Accept the name when this line closes the parenthesis and the suffix is empty, a brace, or throws.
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
    after=${rest:0:$close}
    after=${after#"${after%%[![:space:]]*}"}
    after=${after%"${after##*[![:space:]]}"}
    if [ "$name" = Copyright ] && [ "$after" = C ]; then
      return 1
    fi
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

# Take a bash function name from one source line.
# Input is the line in $1. Output is the name on stdout and status 0, or
# status 1 when the line is not a function header. It has no side effects.
# Local t is the line. It accepts function name or name().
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

# Take a PowerShell function name from one source line.
# Input is the line in $1. Output is the name on stdout and status 0, or
# status 1 when the line does not start with function. It has no side effects.
# Local t is the line. The name may contain a hyphen.
ps_name() {
  local t=$1
  if [[ "$t" =~ ^function[[:space:]]+([A-Za-z_][A-Za-z0-9_-]*) ]]; then
    printf '%s\n' "${BASH_REMATCH[1]}"
    return 0
  fi
  return 1
}

# Take a routine name for one language.
# Input is the language in $1 and the line in $2. Output is the name on
# stdout and status 0, or status 1 when the line is not a routine. It has
# no side effects.
# Local t is the trimmed line. java, bash, and powershell each use their
# own name function. Any other language returns status 1.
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

# Read a source file into the lines array, without carriage returns.
# Input is the path in $1. Output is none. It replaces lines. It reads the
# file and has no other side effects.
# Local row is one line. lines is one entry per source line.
read_lines() {
  local row
  lines=()
  while IFS= read -r row || [ -n "$row" ]; do
    row=${row%$'\r'}
    lines+=("$row")
  done < "$1"
}

# Find the closing brace of a routine, or report that it has none.
# Input is the zero-based start line in $1 and the language in $2. It reads
# lines. Output is two words on stdout: the one-based end line and 1 when a
# brace was seen, or 0 0 when no brace was seen. It has no side effects.
# Locals are start, lang, i, n, p, len, depth, seen, in_block, in_str, esc,
# s, ch, next, and quote. depth counts braces outside strings and comments.
# It walks the source, skipping strings and comments, and returns when the
# depth that was opened returns to zero.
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
      # Skip a character inside a string or a comment. A line comment ends the line.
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
      # Count braces. The routine ends when a brace that was opened returns the depth to zero.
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

# Report whether an added or deleted line falls in a line range of this file.
# Input is the first line in $1 and the last line in $2. It reads slot and
# the added and deleted arrays. Output is status 0 when a line falls in the
# range, and status 1 when none does. It has no side effects.
# Locals are s, e, i, and line. It checks added lines, then deleted lines.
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

# Write each remaining argument as a line of a file.
# Input is the path in $1 and the lines in the remaining arguments. Output
# is none. It replaces the file. It has no other side effects.
# Locals are dest and row. An empty argument list leaves an empty file.
write_rows() {
  local dest=$1 row
  shift
  : >"$dest"
  for row in "$@"; do
    printf '%s\n' "$row" >>"$dest"
  done
}

# Print one routine or hunk block.
# Input is the path in $1, the line in $2, the kind in $3, the name in $4,
# and the body file in $5. Output is the file, line, kind, and name lines,
# the body, and a --- line, on stdout. It reads the body file. It has no
# other side effects.
# Locals are path, line, kind, name, body, and row. An empty body file
# prints no body lines.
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

# Print the routines a diff touches, and the added lines that fall outside them.
# Input is the file slot in $1, the path in $2, and the language in $3. It
# reads the source file and the hunk arrays. Output is the blocks on stdout
# through emit_body. A path that leaves the working directory or an
# unreadable file calls fail, which exits 8. It writes temporary body files
# under work.
# Locals are slot, path, lang, lines, the span arrays, the emit arrays, the
# hunk arrays, i, nlines, name, span, end, braced, ln, j, h, a, rows, covered,
# s, e, next, first, dest, and kind_word.
# It records each routine, keeps those the diff hits, collects added lines
# outside them, and prints both in line order.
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
  # Record each routine that is not inside an earlier braced routine.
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
  # The next routine starts at the following span, or one past the last line.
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
  # Keep a braced routine whose range the diff hits. For an unbraced routine, keep the added lines, or the declaration line when the range is hit only by a deletion.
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
  # Collect added lines that fall outside the routines already kept.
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
  # Print routines and outside hunks in line order.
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

# Print each hunk's added lines for a file that is not parsed as routines.
# Input is the file slot in $1 and the path in $2. It reads the hunk and
# added arrays. Output is one hunk block per hunk that added lines, on
# stdout. A path that leaves the working directory calls fail, which exits 8.
# It writes temporary body files under work. It has no other side effects.
# Locals are slot, path, h, a, first, dest, and rows.
# It rejects a leaving path, then walks this file's hunks, writes the added
# lines, and prints each hunk.
emit_hunks() {
  local slot=$1 path=$2 h a first dest
  local -a rows=()
  if leaves_work "$path"; then
    fail "path leaves the working directory: $path"
  fi
  h=0
  # For each hunk of this file, write its added lines and print the hunk.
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

# Temporary directory for routine and hunk bodies. The exit trap removes it.
work=$(mktemp -d) || fail "cannot make a work directory"
# Remove the work directory.
# Input is none. Output is none. It removes work. It has no other side effects.
# It removes work.
trap 'rm -rf "$work"' EXIT

parse_diff

# Index into file_path. kind is java, powershell, bash, or hunk for that file.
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
