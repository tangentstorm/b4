#!/bin/sh
# Run board-test.bend. A check of font.bend needs more than 2 GB of memory, and
# these tests do not look at glyphs. So the test runs on a copy of the
# sources that has a blank font. The copy also has no Mouse case: Bend 2.0.41
# (the CI version) replaced that event, and the tests call retarget directly.
set -eu
HERE=$(CDPATH= cd "$(dirname "$0")" && pwd)
BEND=${BEND:-bend}
WORK=$(mktemp -d)
trap 'rm -rf "$WORK"' EXIT
for file in vm.bend text.bend b4i.bend board.bend board-test.bend poll_stdin.c poll_stdin.js; do
  cp "$HERE/$file" "$WORK/$file"
done
sed '/^    case Mouse{/,+1d' "$HERE/board.bend" > "$WORK/board.bend"
cat > "$WORK/font.bend" <<'FONT'
import Base

def glyph(+ch: U32, +row: U32) -> U32:
  U32.and(U32.add(ch, row), 0)
FONT
status=0
(cd "$WORK" && "$BEND" board-test.bend) > "$WORK/out" 2>&1 || status=$?
cat "$WORK/out"
if [ "$status" -ne 0 ] || grep -q '^FAIL' "$WORK/out" || ! grep -q '^all checks ran$' "$WORK/out"; then
  echo "board-test: failed" >&2
  exit 1
fi
