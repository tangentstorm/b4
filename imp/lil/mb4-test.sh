#!/bin/sh
# Tests for the lil VM module mb4.deck, for rules that the shared
# tanco suites do not cover. Needs lilt. No network.
# Usage: sh imp/lil/mb4-test.sh
set -eu
ROOT=$(CDPATH= cd "$(dirname "$0")/../.." && pwd)
cd "$ROOT"
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT
unset B4_TANCO_INPUT

fails=0
ok() {
  if [ "$2" = "$3" ]; then
    echo "ok   $1"
  else
    echo "FAIL $1: got '$2', expected '$3'"
    fails=1
  fi
}
# run NAME: run the commands in $work/NAME.txt with the b4i wrapper
run() {
  timeout -k 2 30 lilt imp/lil/b4i.lil "$work/$1.txt" </dev/null
}

# A character literal assembles to its character code. A quote alone is a space.
printf '%s\n' ":100 'a ' 'z" "?100x /q" > "$work/chars.txt"
ok "assembly: 'c writes the character code" "$(run chars)" \
  "61 20 7A 00 00 00 00 00 00 00 00 00 00 00 00 00"

# io 'x and io 'd, with a space and a single quote in the file name.
name="$work/it's a file"
: > "$name"
{
  printf ':400 "%s" 0\n' "$name"
  printf '%s\n' "400 'x io ?d zp" "400 'd io" "400 'x io ?d /q"
} > "$work/files.txt"
ok "io 'x finds a file, io 'd deletes it" "$(run files)" "ds: [-1]
ds: [0]"
if [ -e "$name" ]; then
  echo "FAIL io 'd: the file is still there"
  fails=1
else
  echo "ok   io 'd: the file is gone"
fi

# io 'p has 16 slots. The next process gets -1. /C makes the slots free.
{
  printf '%s\n' ':300 "sleep 20" 0'
  i=0
  while [ $i -lt 16 ]; do
    printf '%s\n' "300 'p io zp"
    i=$((i + 1))
  done
  printf '%s\n' "300 'p io ?d" "/C" ':300 "sleep 20" 0' "300 'p io ?d" "/C /q"
} > "$work/slots.txt"
ok "io 'p gives -1 when the 16 slots are full, and /C frees them" "$(run slots)" "ds: [-1]
ds: [0]"

# /C stops the whole process tree, not only the shell and its children.
# deep.sh makes a chain of three shells. The last one writes the marker.
cat > "$work/deep.sh" <<DEEP
sh -c 'sh -c "sleep 1; touch $work/deep-marker" & wait' &
wait
DEEP
# gone.sh starts a process and ends at once, so the process has no parent
# in the tree. Only the process group can find it.
cat > "$work/gone.sh" <<GONE
(sleep 1; touch "$work/gone-marker") &
GONE
for t in deep gone; do
  {
    printf ':300 "sh %s/%s.sh" 0\n' "$work" "$t"
    printf '%s\n' "300 'p io zp" "C8 'S io" "/C" "7D0 'S io /q"
  } > "$work/$t.txt"
done
run deep
if [ -e "$work/deep-marker" ]; then
  echo "FAIL /C left a process three levels down"
  fails=1
else
  echo "ok   /C stops a process three levels down"
fi
if command -v setsid >/dev/null 2>&1; then
  run gone
  if [ -e "$work/gone-marker" ]; then
    echo "FAIL /C left a process whose parent was gone"
    fails=1
  else
    echo "ok   /C stops a process whose parent is gone"
  fi
else
  echo "skip /C and a process whose parent is gone: no setsid"
fi

# io 'S waits. A count of zero or less does not wait and is not an error.
printf '%s\n' "0 'S io -5 'S io 1 'S io ?d /q" > "$work/sleep.txt"
ok "io 'S takes its argument" "$(run sleep)" "ds: []"

# Without a shell (as in Decker) the shell operations report "no: io".
cat > "$work/noshell.lil" <<'LIL'
mb4:read["imp/lil/mb4.deck"].modules.mb4.value
mb4.set_echo[on echo s do print[s] end]
mb4.b4i["400 'x io"]
mb4.b4i["'h 'e io"]
LIL
ok "without a shell, io 'x reports no: io" \
  "$(timeout -k 2 30 lilt "$work/noshell.lil" </dev/null)" "no: io 'x
h"

if [ "$fails" = 0 ]; then
  echo "All lil mb4 tests passed."
else
  exit 1
fi
