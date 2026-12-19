#!/usr/bin/env bash
# Read or write one item in z390-config.json.
# Input is get or set, --item NAME, and for set also --default yes or no.
# set reads one line from stdin as the value. --file PATH selects the store.
# When --file is omitted the store is z390-config.json beside this skill.
# Output for get is one JSON line on stdout, status stored or absent, and
# exit 0. set writes the store and exits 0 with no stdout. A bad argument
# or a bad store writes z390-config: on stderr and exits 8.
# An unexpected failure writes z390-config: unexpected failure and the line number, and exits 8.
# It reads and writes the store file. set creates the store when it is
# absent. It does not change the caller's directory.
# It checks the arguments, reads the set line, loads the store, then either
# prints the item or replaces it and writes the store.

set -e
set -E
# LC_ALL keeps the script's text comparisons in the C locale.
export LC_ALL=C

# Report an error and stop.
# Input is the message words in $*. Output is z390-config: and that text on
# stderr, and exit 8. It has no side effects.
# It writes the line and exits.
fail() {
  printf '%s\n' "z390-config: $*" >&2
  exit 8
}

# Report an unexpected failure and stop.
# Input is none. Output is z390-config: unexpected failure and the line
# number on stderr, and exit 8. It has no side effects.
# It writes the line and exits.
trap 'printf "%s\n" "z390-config: unexpected failure at line $LINENO" >&2; exit 8' ERR

# Tab, line feed, and carriage return, used when skipping JSON whitespace.
ws_tab=$'\t'
ws_lf=$'\n'
ws_cr=$'\r'

# Directory of this script, the skill directory above it, and the default store path.
script_dir=$(CDPATH= cd -- "$(dirname "$0")" && pwd)
skill_dir=$(CDPATH= cd -- "$script_dir/.." && pwd)
default_file=$skill_dir/z390-config.json

# get or set. item is the requested name. item_set is 1 after --item.
# default_word is yes or no. default_set is 1 after --default.
# file_path is the store, filled from default_file when --file is omitted.
op=
item=
item_set=0
default_word=
default_set=0
file_path=

while [ $# -gt 0 ]; do
  case "$1" in
    get|set)
      [ -z "$op" ] || fail "unusable arguments: $1"
      op=$1
      shift
      ;;
    --item)
      [ $# -ge 2 ] || fail "unusable arguments: --item needs a value"
      [ "$item_set" -eq 0 ] || fail "unusable arguments: --item"
      item=$2
      item_set=1
      shift 2
      ;;
    --default)
      [ $# -ge 2 ] || fail "unusable arguments: --default needs a value"
      [ "$default_set" -eq 0 ] || fail "unusable arguments: --default"
      default_word=$2
      default_set=1
      shift 2
      ;;
    --file)
      [ $# -ge 2 ] || fail "unusable arguments: --file needs a value"
      [ -z "$file_path" ] || fail "unusable arguments: --file"
      file_path=$2
      shift 2
      ;;
    *)
      fail "unusable arguments: $1"
      ;;
  esac
done

[ -n "$op" ] || fail "unusable arguments: get or set is required"
[ "$item_set" -eq 1 ] || fail "unusable arguments: --item is required"
if [ "$op" = "get" ] && [ "$default_set" -eq 1 ]; then
  fail "unusable arguments: --default"
fi
if [ "$op" = "set" ]; then
  [ "$default_set" -eq 1 ] || fail "unusable arguments: --default needs yes or no"
  case "$default_word" in
    yes|no) ;;
    *) fail "unusable arguments: --default needs yes or no" ;;
  esac
fi

if [ -z "$file_path" ]; then
  file_path=$default_file
fi

# The store text, the current index in it, and its length.
# ch is the character at json_i. tok is the last string or boolean read.
json=
json_i=0
json_n=0
ch=
tok=
# Item names, values, and default flags, in the same order.
item_names=()
item_values=()
item_defaults=()

# Report input this store does not accept, and stop.
# Input is an optional location in $1. Output is z390-config: unsupported
# input on stderr and exit 8, through fail. It has no other side effects.
# It calls fail with the location when one was given.
unsupported() {
  if [ -n "${1-}" ]; then
    fail "unsupported input in $1"
  fi
  fail "unsupported input"
}

# Accept a byte that a z390 text file may contain.
# Input is the byte value in $1. Output is status 0 when the byte is
# allowed, and status 1 when it is not. It has no side effects.
# Local code is that byte. A byte from 32 through 127 is allowed, as are
# tab, LF, VT, FF, CR, DC1, and EM.
byte_ok() {
  local code=$1
  if [ "$code" -ge 32 ] && [ "$code" -lt 128 ]; then
    return 0
  fi
  case "$code" in
    9|10|11|12|13|17|25) return 0 ;;
  esac
  return 1
}

# Reject a file that contains a byte this store does not accept.
# Input is the file path in $1 and the location text in $2. Output is none.
# It calls unsupported, which exits 8, when a byte is not allowed. It reads
# the file and has no other side effects.
# Locals are target, where, and b. It lists each byte with od and tests it.
scan_od_bytes() {
  local target=$1 where=$2 b
  for b in $(od -An -tu1 -v "$target"); do
    byte_ok "$b" || unsupported "$where"
  done
}

# Read one stdin line into value, without the line ending.
# Input is one line of bytes on stdin. Output is none. It sets value to
# that line. A byte that is not allowed calls unsupported, which exits 8.
# It reads stdin and has no other side effects.
# Locals are nums, n, ch, last, and acc. A trailing CR before LF is dropped.
read_set_line() {
  local nums n ch last
  local -a acc=()
  nums=$(od -An -tu1 -v)
  value=
  for n in $nums; do
    if [ "$n" -eq 10 ]; then
      break
    fi
    byte_ok "$n" || unsupported "stdin"
    acc+=("$n")
  done
  if [ "${#acc[@]}" -gt 0 ]; then
    last=$((${#acc[@]} - 1))
    if [ "${acc[$last]}" -eq 13 ]; then
      unset "acc[$last]"
    fi
  fi
  for n in "${acc[@]}"; do
    printf -v ch '%b' "$(printf '\\%03o' "$n")"
    value+="$ch"
  done
}

# Escape one string for a JSON string literal.
# Input is the text in $1. Output is the escaped text on stdout, with no
# added line ending. It has no side effects.
# Locals are s, i, n, c, code, and out. Quotes, backslashes, and the usual
# controls become JSON escapes. A control below 32 becomes \u00xx.
json_escape() {
  local s=$1 i n c code out
  s=${s-}
  n=${#s}
  i=0
  out=
  while [ "$i" -lt "$n" ]; do
    c=${s:i:1}
    case "$c" in
      '"') out+='\"' ;;
      '\') out+='\\' ;;
      $'\b') out+='\b' ;;
      $'\f') out+='\f' ;;
      $'\n') out+='\n' ;;
      $'\r') out+='\r' ;;
      $'\t') out+='\t' ;;
      *)
        code=$(printf '%d' "'$c")
        if [ "$code" -lt 32 ]; then
          out+=$(printf '\\u%04x' "$code")
        else
          out+=$c
        fi
        ;;
    esac
    i=$((i + 1))
  done
  printf '%s' "$out"
}

# Put the character at json_i into ch, or leave ch empty at the end.
# Input is none. It reads json, json_i, and json_n. Output is none. It sets
# ch. It has no other side effects.
# It copies one character, or clears ch when json_i is past the text.
# Vetted as a separate routine.
peek_ch() {
  if [ "$json_i" -ge "$json_n" ]; then
    ch=
  else
    ch=${json:json_i:1}
  fi
}

# Report whether one character is JSON whitespace.
# Input is the character in $1. Output is status 0 for space, tab, LF, or
# CR, using ws_tab, ws_lf, and ws_cr, and status 1 otherwise. It has no
# side effects.
# It compares the character with those four.
# Vetted as a separate routine.
is_ws() {
  [ "$1" = " " ] || [ "$1" = "$ws_tab" ] || [ "$1" = "$ws_lf" ] || [ "$1" = "$ws_cr" ]
}

# Advance json_i past JSON whitespace and set ch to the next character.
# Input is none. It reads json. Output is none. It updates json_i and ch.
# It has no other side effects.
# It steps while the current character is whitespace.
skip_ws() {
  while [ "$json_i" -lt "$json_n" ]; do
    ch=${json:json_i:1}
    if is_ws "$ch"; then
      json_i=$((json_i + 1))
    else
      return 0
    fi
  done
  ch=
}

# Require the next non-whitespace character and step past it.
# Input is the required character in $1. Output is none. It updates json_i
# and ch. A different character calls fail, which exits 8. It has no other
# side effects.
# Local want is the required character. It skips whitespace, checks ch, and
# advances one character.
expect_ch() {
  local want=$1
  skip_ws
  peek_ch
  [ "$ch" = "$want" ] || fail "invalid JSON in $file_path"
  json_i=$((json_i + 1))
}

# Read one JSON string into tok.
# Input is none. It reads json from json_i, which must be at the opening
# quote. Output is none. It sets tok and advances json_i past the closing
# quote. Invalid JSON calls fail, and a byte or escape this store does not
# accept calls unsupported. Both exit 8. oct and decoded are assigned here
# and remain after the routine ends.
# Locals are c, esc, hex, and code. oct and decoded hold one \u escape
# and remain after the routine ends.
# It requires the opening quote, then copies characters and decodes escapes
# until the closing quote.
parse_string() {
  local c esc hex code
  tok=
  # Require the opening quote. The scan below starts on the first character inside it.
  peek_ch
  [ "$ch" = '"' ] || fail "invalid JSON in $file_path"
  json_i=$((json_i + 1))
  # Copy characters into tok. A closing quote ends the string. An escape is decoded.
  while [ "$json_i" -lt "$json_n" ]; do
    c=${json:json_i:1}
    json_i=$((json_i + 1))
    case "$c" in
      '"') return 0 ;;
      '\')
        [ "$json_i" -lt "$json_n" ] || fail "invalid JSON in $file_path"
        esc=${json:json_i:1}
        json_i=$((json_i + 1))
        case "$esc" in
          '"') tok+='"' ;;
          '\') tok+='\' ;;
          '/') tok+='/' ;;
          'b') unsupported "$file_path" ;;
          'f') tok+=$'\f' ;;
          'n') tok+=$'\n' ;;
          'r') tok+=$'\r' ;;
          't') tok+=$'\t' ;;
          'u')
            hex=${json:json_i:4}
            [ "${#hex}" -eq 4 ] || fail "invalid JSON in $file_path"
            case "$hex" in
              *[!0-9a-fA-F]*) fail "invalid JSON in $file_path" ;;
            esac
            json_i=$((json_i + 4))
            code=$((16#$hex))
            byte_ok "$code" || unsupported "$file_path"
            oct=$(printf '%03o' "$code")
            printf -v decoded "\\${oct}"
            tok+="$decoded"
            ;;
          *) fail "invalid JSON in $file_path" ;;
        esac
        ;;
      *)
        code=$(printf '%d' "'$c")
        byte_ok "$code" || unsupported "$file_path"
        tok+=$c
        ;;
    esac
  done
  fail "invalid JSON in $file_path"
}

# Read true or false into tok.
# Input is none. It reads json from json_i. Output is none. It sets tok to
# true or false and advances json_i past that word. Any other text calls
# fail, which exits 8. It has no other side effects.
# Locals are rest and next. The character after the word must be a JSON
# delimiter or whitespace, or the end of the text.
parse_bool() {
  local rest next
  rest=${json:json_i}
  if [ "${rest:0:4}" = "true" ]; then
    next=${json:json_i+4:1}
    if [ -n "$next" ] && [ "$next" != "," ] && [ "$next" != "}" ] && [ "$next" != "]" ] && ! is_ws "$next"; then
      fail "invalid JSON in $file_path"
    fi
    json_i=$((json_i + 4))
    tok=true
    return 0
  fi
  if [ "${rest:0:5}" = "false" ]; then
    next=${json:json_i+5:1}
    if [ -n "$next" ] && [ "$next" != "," ] && [ "$next" != "}" ] && [ "$next" != "]" ] && ! is_ws "$next"; then
      fail "invalid JSON in $file_path"
    fi
    json_i=$((json_i + 5))
    tok=false
    return 0
  fi
  fail "invalid JSON in $file_path"
}

# Find an item name in item_names.
# Input is the name in $1. Output is the index on stdout, or -1 when the
# name is absent, with no added line ending. It reads item_names. It has
# no side effects.
# Local name is the requested name. Local i is the index. It returns the
# first match.
name_index() {
  local name=$1 i
  for i in "${!item_names[@]}"; do
    if [ "$name" = "${item_names[$i]}" ]; then
      printf '%s' "$i"
      return 0
    fi
  done
  printf '%s' "-1"
}

# Read one item object and append it to the store arrays.
# Input is the item name in $1. It reads json from json_i, at the opening
# brace. Output is none. It appends the name, value, and default flag to
# item_names, item_values, and item_defaults, and advances json_i past the
# object. A missing value, a duplicate name, or invalid JSON calls fail,
# which exits 8. It has no other side effects.
# Locals are name, key, seen_value, seen_default, val, def, and existing.
# A missing default is stored as false.
# It requires an object, reads the value and default members, then stores
# the item when the name is new.
parse_one_item() {
  local name=$1 key seen_value seen_default val def existing
  seen_value=0
  seen_default=0
  val=
  def=
  # Require an object. An immediate closing brace has no value.
  expect_ch '{'
  skip_ws
  peek_ch
  if [ "$ch" = "}" ]; then
    fail "item $name has no value"
  fi
  # Read each member. value is a string. default is a boolean. A comma continues.
  while true; do
    skip_ws
    parse_string
    key=$tok
    expect_ch ':'
    skip_ws
    if [ "$key" = "value" ]; then
      [ "$seen_value" -eq 0 ] || fail "invalid JSON in $file_path"
      peek_ch
      [ "$ch" = '"' ] || fail "item $name value is not a string"
      parse_string
      val=$tok
      seen_value=1
    elif [ "$key" = "default" ]; then
      [ "$seen_default" -eq 0 ] || fail "invalid JSON in $file_path"
      peek_ch
      case "$ch" in
        t|f) ;;
        *) fail "item $name default is not a boolean" ;;
      esac
      parse_bool
      def=$tok
      seen_default=1
    else
      fail "unsupported JSON in $file_path: unexpected member $key"
    fi
    skip_ws
    peek_ch
    if [ "$ch" = "," ]; then
      json_i=$((json_i + 1))
      continue
    fi
    if [ "$ch" = "}" ]; then
      json_i=$((json_i + 1))
      break
    fi
    fail "invalid JSON in $file_path"
  done
  # Require value, treat a missing default as false, and reject a duplicate name.
  [ "$seen_value" -eq 1 ] || fail "item $name has no value"
  if [ "$seen_default" -eq 0 ]; then
    def=false
  fi
  existing=$(name_index "$name")
  [ "$existing" = "-1" ] || fail "invalid JSON in $file_path: duplicate item $name"
  item_names+=("$name")
  item_values+=("$val")
  item_defaults+=("$def")
}

# Read the items object into the store arrays.
# Input is none. It reads json from json_i, at the opening brace. Output is
# none. It fills item_names, item_values, and item_defaults through
# parse_one_item, and advances json_i past the object. Invalid JSON calls
# fail, which exits 8. local_name is the item name just read and remains
# after the routine ends.
# An empty object stores nothing.
# It accepts an empty object, then reads each name and its item object.
parse_items() {
  # An empty object is an empty store.
  expect_ch '{'
  skip_ws
  peek_ch
  if [ "$ch" = "}" ]; then
    json_i=$((json_i + 1))
    return 0
  fi
  # Read each item name and the object that follows it. A comma continues.
  while true; do
    skip_ws
    parse_string
    local_name=$tok
    expect_ch ':'
    parse_one_item "$local_name"
    skip_ws
    peek_ch
    if [ "$ch" = "," ]; then
      json_i=$((json_i + 1))
      continue
    fi
    if [ "$ch" = "}" ]; then
      json_i=$((json_i + 1))
      break
    fi
    fail "invalid JSON in $file_path"
  done
}

# Read the root object, which must contain items and nothing after it.
# Input is none. It reads json from the start. Output is none. It fills
# the store arrays through parse_items and advances json_i to the end.
# Invalid JSON calls fail, which exits 8. It has no other side effects.
# Locals are key and seen_items. The only member is items.
# It requires an object, reads the items member, then rejects trailing text.
parse_root() {
  local key seen_items
  seen_items=0
  # Require an object. An immediate closing brace has no items member.
  expect_ch '{'
  skip_ws
  peek_ch
  [ -n "$ch" ] || fail "invalid JSON in $file_path"
  if [ "$ch" = "}" ]; then
    fail "invalid JSON in $file_path: items is missing"
  fi
  # The only member is items. A comma continues. A closing brace ends the object.
  while true; do
    skip_ws
    parse_string
    key=$tok
    expect_ch ':'
    if [ "$key" = "items" ]; then
      [ "$seen_items" -eq 0 ] || fail "invalid JSON in $file_path: duplicate items"
      seen_items=1
      parse_items
    else
      fail "unsupported JSON in $file_path: unexpected member $key"
    fi
    skip_ws
    peek_ch
    if [ "$ch" = "," ]; then
      json_i=$((json_i + 1))
      continue
    fi
    if [ "$ch" = "}" ]; then
      json_i=$((json_i + 1))
      break
    fi
    fail "invalid JSON in $file_path"
  done
  # Require the items member, and require that nothing follows the root object.
  [ "$seen_items" -eq 1 ] || fail "invalid JSON in $file_path: items is missing"
  skip_ws
  [ "$json_i" -ge "$json_n" ] || fail "invalid JSON in $file_path"
}

# Load the store file into the item arrays.
# Input is none. It reads file_path. Output is none. It replaces
# item_names, item_values, and item_defaults. A path that is not a file,
# a disallowed byte, or invalid JSON calls fail, which exits 8. It reads
# the file and has no other side effects.
# An absent file is an empty store. Otherwise the file is checked and parsed.
load_store() {
  item_names=()
  item_values=()
  item_defaults=()
  # No file means the empty store: the item's value is not specified.
  if [ ! -e "$file_path" ]; then
    return 0
  fi
  # Reject a path that exists and is not a file.
  if [ ! -f "$file_path" ]; then
    fail "not a file: $file_path"
  fi
  # Reject a disallowed byte, or empty or invalid JSON, then parse the root.
  scan_od_bytes "$file_path" "$file_path"
  json=$(<"$file_path")
  json_n=${#json}
  json_i=0
  if [ "$json_n" -eq 0 ]; then
    fail "invalid JSON in $file_path"
  fi
  parse_root
}

# Write the item arrays back to the store file.
# Input is none. It reads file_path and the item arrays. Output is none.
# It replaces the store file. When the store exists and is not writable the
# test of writable fails the script through set -e, after the temporary
# file has been written. writable is assigned here and remains after the
# routine ends.
# Locals are tmp, i, n, esc_name, esc_value, comma, def_text, and body.
# writable is 0 when the existing store cannot be replaced.
# It builds the JSON text, writes a temporary file, and replaces the store
# when the store is writable.
write_store() {
  local tmp i n esc_name esc_value comma def_text body
  tmp="${file_path}.tmp.$$"
  # Build the root object. Each item has value and default. A comma follows every item but the last.
  body='{'
  body+=$'\n'
  body+='  "items": {'
  n=${#item_names[@]}
  if [ "$n" -eq 0 ]; then
    body+=$'\n'
  fi
  i=0
  while [ "$i" -lt "$n" ]; do
    esc_name=$(json_escape "${item_names[$i]}")
    esc_value=$(json_escape "${item_values[$i]}")
    def_text=${item_defaults[$i]}
    comma=
    if [ $((i + 1)) -lt "$n" ]; then
      comma=','
    fi
    body+=$'\n'
    body+="    \"$esc_name\": {"
    body+=$'\n'
    body+="      \"value\": \"$esc_value\","
    body+=$'\n'
    body+="      \"default\": $def_text"
    body+=$'\n'
    body+="    }$comma"
    i=$((i + 1))
  done
  body+=$'\n'
  body+='  }'
  body+=$'\n'
  body+='}'
  body+=$'\n'
  # Write the temporary file, then replace the store when the store is writable.
  printf '%s' "$body" >"$tmp"
  writable=1
  if [ -e "$file_path" ] && [ ! -w "$file_path" ]; then
    writable=0
  fi
  [ "$writable" -eq 1 ]
  mv -f "$tmp" "$file_path"
}

# Print one stored item as a JSON status line.
# Input is the value in $1 and the default flag text in $2. Output is one
# JSON line on stdout. It has no side effects.
# Local esc is the value escaped for JSON. The line has status stored.
emit_stored() {
  local esc
  esc=$(json_escape "$1")
  printf '%s\n' "{\"status\":\"stored\",\"value\":\"$esc\",\"default\":$2}"
}

# The value read from stdin for set. get leaves it empty.
value=
if [ "$op" = "set" ]; then
  read_set_line
fi

if [ "$op" = "set" ] && [ ! -e "$file_path" ]; then
  printf '%s\n' '{"items":{}}' >"$file_path" || fail "cannot create $file_path"
fi
load_store

if [ "$op" = "get" ]; then
  # Index of the requested item, or -1 when it is absent.
idx=$(name_index "$item")
  if [ "$idx" = "-1" ]; then
    printf '%s\n' '{"status":"absent"}'
    exit 0
  fi
  emit_stored "${item_values[$idx]}" "${item_defaults[$idx]}"
  exit 0
fi

# Index of the requested item, or -1 when it is absent.
idx=$(name_index "$item")
if [ "$idx" = "-1" ]; then
  item_names+=("$item")
  item_values+=("$value")
  if [ "$default_word" = "yes" ]; then
    item_defaults+=("true")
  else
    item_defaults+=("false")
  fi
else
  item_values[$idx]=$value
  if [ "$default_word" = "yes" ]; then
    item_defaults[$idx]=true
  else
    item_defaults[$idx]=false
  fi
fi
write_store
exit 0
