#!/usr/bin/env bash
# Read or write one item in z390-config.json.

set -e
set -E
export LC_ALL=C

fail() {
  printf '%s\n' "z390-config: $*" >&2
  exit 8
}

trap 'printf "%s\n" "z390-config: unexpected failure at line $LINENO" >&2; exit 8' ERR

ws_tab=$'\t'
ws_lf=$'\n'
ws_cr=$'\r'

script_dir=$(CDPATH= cd -- "$(dirname "$0")" && pwd)
skill_dir=$(CDPATH= cd -- "$script_dir/.." && pwd)
default_file=$skill_dir/z390-config.json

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

json=
json_i=0
json_n=0
ch=
tok=
item_names=()
item_values=()
item_defaults=()

unsupported() {
  if [ -n "${1-}" ]; then
    fail "unsupported input in $1"
  fi
  fail "unsupported input"
}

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

scan_od_bytes() {
  local target=$1 where=$2 b
  for b in $(od -An -tu1 -v "$target"); do
    byte_ok "$b" || unsupported "$where"
  done
}

read_set_line() {
  local nums n ch last
  local -a acc=()
  nums=$(od -An -tu1 -v)
  value=
  for n in $nums; do
    if [ "$n" -eq 10 ]; then
      break
    fi
    byte_ok "$n" || unsupported ""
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

# Vetted as a separate routine.
peek_ch() {
  if [ "$json_i" -ge "$json_n" ]; then
    ch=
  else
    ch=${json:json_i:1}
  fi
}

# Vetted as a separate routine.
is_ws() {
  [ "$1" = " " ] || [ "$1" = "$ws_tab" ] || [ "$1" = "$ws_lf" ] || [ "$1" = "$ws_cr" ]
}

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

expect_ch() {
  local want=$1
  skip_ws
  peek_ch
  [ "$ch" = "$want" ] || fail "invalid JSON in $file_path"
  json_i=$((json_i + 1))
}

parse_string() {
  local c esc hex code
  tok=
  peek_ch
  [ "$ch" = '"' ] || fail "invalid JSON in $file_path"
  json_i=$((json_i + 1))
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

parse_one_item() {
  local name=$1 key seen_value seen_default val def existing
  seen_value=0
  seen_default=0
  val=
  def=
  expect_ch '{'
  skip_ws
  peek_ch
  if [ "$ch" = "}" ]; then
    fail "item $name has no value"
  fi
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

parse_items() {
  expect_ch '{'
  skip_ws
  peek_ch
  if [ "$ch" = "}" ]; then
    json_i=$((json_i + 1))
    return 0
  fi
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

parse_root() {
  local key seen_items
  seen_items=0
  expect_ch '{'
  skip_ws
  peek_ch
  [ -n "$ch" ] || fail "invalid JSON in $file_path"
  if [ "$ch" = "}" ]; then
    fail "invalid JSON in $file_path: items is missing"
  fi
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
  [ "$seen_items" -eq 1 ] || fail "invalid JSON in $file_path: items is missing"
  skip_ws
  [ "$json_i" -ge "$json_n" ] || fail "invalid JSON in $file_path"
}

load_store() {
  item_names=()
  item_values=()
  item_defaults=()
  # No file means the empty store: the item's value is not specified.
  if [ ! -e "$file_path" ]; then
    return 0
  fi
  if [ ! -f "$file_path" ]; then
    fail "not a file: $file_path"
  fi
  scan_od_bytes "$file_path" "$file_path"
  json=$(<"$file_path")
  json_n=${#json}
  json_i=0
  if [ "$json_n" -eq 0 ]; then
    fail "invalid JSON in $file_path"
  fi
  parse_root
}

write_store() {
  local tmp i n esc_name esc_value comma def_text body
  tmp="${file_path}.tmp.$$"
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
  printf '%s' "$body" >"$tmp"
  writable=1
  if [ -e "$file_path" ] && [ ! -w "$file_path" ]; then
    writable=0
  fi
  [ "$writable" -eq 1 ]
  mv -f "$tmp" "$file_path"
}

emit_stored() {
  local esc
  esc=$(json_escape "$1")
  printf '%s\n' "{\"status\":\"stored\",\"value\":\"$esc\",\"default\":$2}"
}

value=
if [ "$op" = "set" ]; then
  read_set_line
fi

if [ "$op" = "set" ] && [ ! -e "$file_path" ]; then
  printf '%s\n' '{"items":{}}' >"$file_path" || fail "cannot create $file_path"
fi
load_store

if [ "$op" = "get" ]; then
  idx=$(name_index "$item")
  if [ "$idx" = "-1" ]; then
    printf '%s\n' '{"status":"absent"}'
    exit 0
  fi
  emit_stored "${item_values[$idx]}" "${item_defaults[$idx]}"
  exit 0
fi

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
