#!/usr/bin/env bash
# Hands a git change to Antigravity CLI for a read-only review and refuses to pass off a run that did not really review.
#
# Usage: agy-review.sh [--force] <out-dir> [<commit> | <range>]
#   no target  -> uncommitted changes (staged + unstaged) and untracked text files
#   <commit>   -> that commit; <range> (A..B) -> git diff A..B
# Run from inside the repository. Writes changes.diff, untracked.txt, out.json, err.txt into <out-dir>.
# Exit: 0 reviewed, 1 failed, 2 usage, 3 change too large (rerun with --force after the user agrees), 4 nothing to review.

set -euo pipefail

readonly MAX_LINES=3000
readonly PRINT_TIMEOUT=10m
readonly EXIT_FAIL=1
readonly EXIT_USAGE=2
readonly EXIT_TOO_LARGE=3
readonly EXIT_EMPTY=4

skill_dir=$(cd "$(dirname "$0")" && pwd)

die() { echo "agy-review: $1" >&2; exit "${2:-$EXIT_FAIL}"; }

# agy is a native Windows program there; it cannot read MSYS paths.
native() { if command -v cygpath >/dev/null 2>&1; then cygpath -m "$1"; else printf '%s' "$1"; fi; }

# Unlike wc -l, counts a last line that has no trailing newline.
count_lines() { awk 'END { print NR }' "$1"; }

force=0
if [ "${1:-}" = "--force" ]; then force=1; shift; fi
[ $# -ge 1 ] && [ $# -le 2 ] || die "usage: agy-review.sh [--force] <out-dir> [<commit> | <range>]" "$EXIT_USAGE"
out_dir=$1
target=${2:-}

agy=$(command -v agy || true)
if [ -z "$agy" ] && [ -n "${LOCALAPPDATA:-}" ]; then
  candidate="$(cygpath -u "$LOCALAPPDATA")/agy/bin/agy.exe"
  [ -x "$candidate" ] && agy=$candidate
fi
[ -n "$agy" ] || die "agy (Antigravity CLI) not found in PATH or %LOCALAPPDATA%/agy/bin"

# Resolve before cd: a relative out-dir would otherwise land inside the repository and change git status mid-review.
mkdir -p "$out_dir"
out_dir=$(cd "$out_dir" && pwd)

root=$(git rev-parse --show-toplevel 2>/dev/null) || die "not inside a git repository"
cd "$root"

diff_file="$out_dir/changes.diff"
untracked_file="$out_dir/untracked.txt"
: > "$untracked_file"

if [ -z "$target" ]; then
  if git rev-parse --verify -q HEAD >/dev/null; then
    git diff HEAD > "$diff_file"
  else
    { git diff --cached; git diff; } > "$diff_file"
  fi
  # Binary and empty files are left out: grep -I treats them as non-matching.
  while IFS= read -r -d '' f; do
    if grep -Iq '' "$f"; then printf '%s\n' "$f" >> "$untracked_file"; fi
  done < <(git ls-files --others --exclude-standard -z)
  kind="uncommitted changes in the working tree"
elif [[ "$target" == *..* ]]; then
  git diff "$target" > "$diff_file" || die "git diff $target failed"
  kind="the commit range $target"
else
  git rev-parse --verify -q "$target^{commit}" >/dev/null || die "not a commit: $target"
  git show --format= --patch "$target" > "$diff_file"
  kind="the commit $target"
fi

diff_lines=$(count_lines "$diff_file")
untracked_lines=0
while IFS= read -r f; do
  untracked_lines=$((untracked_lines + $(count_lines "$f")))
done < "$untracked_file"
total_lines=$((diff_lines + untracked_lines))

[ "$total_lines" -gt 0 ] || die "nothing to review" "$EXIT_EMPTY"

if [ "$total_lines" -gt "$MAX_LINES" ] && [ "$force" -eq 0 ]; then
  echo "change is $total_lines lines (diff $diff_lines + untracked $untracked_lines), over $MAX_LINES"
  git apply --stat "$diff_file" 2>/dev/null || true
  if [ -s "$untracked_file" ]; then
    echo "untracked files:"
    while IFS= read -r f; do echo "  $f ($(count_lines "$f") lines)"; done < "$untracked_file"
  fi
  exit "$EXIT_TOO_LARGE"
fi

untracked_note="There are no untracked files in this change."
if [ -s "$untracked_file" ]; then
  untracked_note="The change also adds new untracked files. Their repository-relative paths are listed one per line in $(native "$untracked_file"); read each of them whole."
fi

prompt="You are reviewing $kind in the git repository at the current directory. The unified diff is in the file $(native "$diff_file"); read it with your file reading tool. $untracked_note The working tree may be newer than the change; for changed lines the diff is authoritative. Read surrounding code in the repository when needed. Use only file reading and search tools; shell commands, file edits and network access are not available. Report only correctness bugs: logic errors, missing failure handling, resource leaks, concurrency issues. Do not report style, naming or formatting. For each finding give the repository-relative file path and the line number on the new side of the diff (or in the untracked file). If there are no bugs, return an empty findings list."

out_json="$out_dir/out.json"
err_txt="$out_dir/err.txt"
before=$(git status --porcelain)

set +e
"$agy" -p "$prompt" \
  --effort high \
  --print-timeout "$PRINT_TIMEOUT" \
  --add-dir "$(native "$out_dir")" \
  --settings "$(native "$skill_dir/settings.json")" \
  --output-format json \
  --json-schema "$(native "$skill_dir/findings.schema.json")" \
  < /dev/null > "$out_json" 2> "$err_txt"
status=$?
set -e

after=$(git status --porcelain)
if [ "$before" != "$after" ]; then
  echo "git status before:"; echo "$before"
  echo "git status after:"; echo "$after"
  die "working tree changed during the review; the result is discarded"
fi

# Headless agy soft-denies tools it cannot ask about and still exits 0, so an empty answer is not "no bugs".
if [ "$status" -ne 0 ] || grep -qi 'denied' "$err_txt" || ! grep -q '"structured_output"' "$out_json"; then
  echo "agy exit: $status"
  echo "--- stderr ($err_txt)"; cat "$err_txt"
  echo "--- stdout ($out_json)"; head -c 2000 "$out_json"; echo
  die "review did not produce findings"
fi

echo "reviewed: $kind ($total_lines lines)"
echo "result: $out_json"
