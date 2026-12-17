#!/usr/bin/env bash
# Locate finding comments, or create or edit one of them.
# The REST comment id is the issuecomment number in the comment url.
# gh's comments[].id is a node id, and the PATCH path does not accept it.

fail() {
  printf '%s\n' "z390-findings-manager: $*" >&2
  exit 8
}

run_gh() {
  local out_file err_file rc quoted
  out_file=$(mktemp)
  err_file=$(mktemp)
  "$@" >"$out_file" 2>"$err_file"
  rc=$?
  if [ "$rc" -ne 0 ]; then
    quoted=$(printf ' %q' "$@")
    printf '%s\n' "z390-findings-manager: gh failed (exit ${rc}):${quoted}" >&2
    cat "$out_file" >&2
    cat "$err_file" >&2
    rm -f "$out_file" "$err_file"
    exit 8
  fi
  GH_OUT=$(cat "$out_file")
  rm -f "$out_file" "$err_file"
}

require_value() {
  if [ $# -lt 2 ] || [ -z "$2" ]; then
    fail "unusable arguments: $1 needs a value"
  fi
}

repo=
pr=
comment_id=
body_file=

while [ $# -gt 0 ]; do
  case "$1" in
    --repo)
      require_value "$@"
      repo=$2
      shift 2
      ;;
    --pr)
      require_value "$@"
      pr=$2
      shift 2
      ;;
    --comment-id)
      require_value "$@"
      comment_id=$2
      shift 2
      ;;
    --body-file)
      require_value "$@"
      body_file=$2
      shift 2
      ;;
    *)
      fail "unusable arguments: $1"
      ;;
  esac
done

if [ -z "$repo" ]; then
  fail "unusable arguments: --repo is required"
fi
owner=${repo%%/*}
name=${repo#*/}
if [ -z "$owner" ] || [ "$owner" = "$repo" ] || [ -z "$name" ] || [ "$name" != "${name#*/}" ]; then
  fail "unusable arguments: --repo must be owner/repo"
fi

if [ -n "$body_file" ] && [ -n "$comment_id" ] && [ -z "$pr" ]; then
  mode=edit
elif [ -n "$body_file" ] && [ -n "$pr" ] && [ -z "$comment_id" ]; then
  mode=create
elif [ -n "$pr" ] && [ -z "$body_file" ] && [ -z "$comment_id" ]; then
  mode=list
else
  fail "unusable arguments: use --repo and --pr to locate, add --body-file to create, or use --repo, --comment-id, and --body-file to edit"
fi

if [ "$mode" = edit ]; then
  case "$comment_id" in
    ''|*[!0-9]*) fail "unusable arguments: --comment-id must be the comment id the script prints" ;;
  esac
fi

if [ "$mode" != list ]; then
  if [ ! -f "$body_file" ] || [ ! -r "$body_file" ]; then
    fail "body file cannot be read: $body_file"
  fi
fi

filter='[.comments[]? | . as $c | ($c.body // "") as $b | ($b | split("\n")) as $lines | select(($lines[0] | startswith("Key: ")) and (($lines[1] // "") | test("^Status: (Open|Resolved)\r?$"))) | {id: ($c.url | split("issuecomment-") | last), key: ($lines[0][5:] | sub("\r$"; "")), status: ($lines[1] | sub("^Status: "; "") | sub("\r$"; "")), body: $b}]'

GH_OUT=
case "$mode" in
  list)
    run_gh gh pr view "$pr" --repo "$repo" --json comments --jq "$filter"
    case "$GH_OUT" in
      *[![:space:]]*) ;;
      *) fail "gh returned no comment list" ;;
    esac
    ;;
  create)
    run_gh gh pr comment "$pr" --repo "$repo" --body-file "$body_file"
    case "$GH_OUT" in
      *[![:space:]]*) ;;
      *) fail "gh returned no comment URL" ;;
    esac
    ;;
  edit)
    run_gh gh api --method PATCH "repos/${repo}/issues/comments/${comment_id}" -F "body=@${body_file}" --jq .html_url
    case "$GH_OUT" in
      ''|*[$' \t\r\n']*|null)
        trimmed=$(printf '%s' "$GH_OUT" | tr -d '[:space:]')
        if [ -z "$trimmed" ] || [ "$GH_OUT" = null ]; then
          fail "gh returned no comment URL"
        fi
        ;;
    esac
    ;;
esac

printf '%s\n' "$GH_OUT"
exit 0
