#!/bin/sh
# Tests for the lilt wrappers b4i.lil and b4h.lil. Needs lilt. No network.
# Usage: sh imp/lil/wrapper-test.sh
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

for w in b4i b4h; do
  # A command file of the caller is read and stays as it is.
  printf '?d /q\n' > "$work/prog.txt"
  out=$(timeout -k 2 20 lilt "imp/lil/$w.lil" "$work/prog.txt" </dev/null)
  ok "$w: a caller file is run" "$out" "ds: []"
  ok "$w: a caller file is kept" "$(cat "$work/prog.txt")" "?d /q"
  out=$(timeout -k 2 20 lilt "imp/lil/$w.lil" "$work/prog.txt" </dev/null)
  ok "$w: a caller file runs a second time" "$out" "ds: []"

  # Test mode: the file is emptied after it is read.
  printf '?d /q\n' > "$work/in.txt"
  out=$(B4_TANCO_INPUT=1 timeout -k 2 20 lilt "imp/lil/$w.lil" "$work/in.txt" </dev/null)
  ok "$w: test mode runs the file" "$out" "ds: []"
  ok "$w: test mode empties the file" "$(cat "$work/in.txt")" ""

  # Test mode: the wrapper waits for a file that is written late.
  : > "$work/late.txt"
  (sleep 0.3; printf '?c /q\n' > "$work/late.txt") &
  out=$(B4_TANCO_INPUT=1 timeout -k 2 20 lilt "imp/lil/$w.lil" "$work/late.txt" </dev/null)
  wait
  ok "$w: test mode waits for a late file" "$out" "cs: []"
done

if [ "$fails" = 0 ]; then
  echo "All lil wrapper tests passed."
else
  exit 1
fi
