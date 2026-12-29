#!/bin/sh
# The allocator is in three files: b4a/mm.b4a.org, b4a/mm.b4a (tangled from it)
# and imp/lean/B4/MM.lean (inline). This test fails if their code differs.
# Usage: sh imp/mm-sync-test.sh [ROOT]
#        sh imp/mm-sync-test.sh --write    tangle b4a/mm.b4a without emacs
set -eu
here=$(CDPATH= cd "$(dirname "$0")/.." && pwd)

# The b4a blocks of the org file, with a blank line between them.
tangle() {
  awk '
    /^#\+end_src/ { on = 0 }
    on { print }
    /^#\+begin_src b4a/ { if (n++) print ""; on = 1 }
  ' "$1"
}

# The text of the b4a! block of the Lean file.
inline() {
  awk '
    /^"#/ { on = 0 }
    on { print }
    /b4a! r#"/ { on = 1 }
  ' "$1"
}

if [ "${1:-}" = "--write" ]; then
  tangle "$here/b4a/mm.b4a.org" > "$here/b4a/mm.b4a"
  exit 0
fi

root=${1:-$here}
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT
fail=0

same() {
  if [ ! -s "$work/a" ]; then
    echo "mm-sync: found no code for: $1" >&2
    fail=1
  elif ! diff "$work/a" "$work/b" >&2; then
    echo "mm-sync: these differ: $1" >&2
    fail=1
  fi
}

# Blank lines do not count. The header comment is not in the Lean file.
tangle "$root/b4a/mm.b4a.org" | sed '/^ *$/d' > "$work/a"
sed '/^ *$/d' "$root/b4a/mm.b4a" > "$work/b"
same "b4a/mm.b4a.org b4a/mm.b4a"

sed '/^ *$/d; /^#/d' "$root/b4a/mm.b4a" > "$work/a"
inline "$root/imp/lean/B4/MM.lean" | sed '/^ *$/d; /^#/d' > "$work/b"
same "b4a/mm.b4a imp/lean/B4/MM.lean"

if [ "$fail" = 0 ]; then
  echo "The copies of mm.b4a agree."
fi
exit $fail
