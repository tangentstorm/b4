#!/bin/sh
# Tests for imp/common.sh. Uses a stub in place of tanco. No network.
# Usage: sh imp/common-test.sh
set -eu
ROOT=$(CDPATH= cd "$(dirname "$0")/.." && pwd)
. "$ROOT/imp/common.sh"

work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT

# The stub joins its arguments and splits them again, as tanco 0.4 does.
# It writes one word per line to $work/argv, then prints $STUB_OUT.
cat > "$work/tanco" <<'STUB'
#!/bin/sh
python3 - "$ARGV_FILE" "$*" <<'PY'
import shlex, sys
open(sys.argv[1], 'w').write('\n'.join(shlex.split(sys.argv[2])) + '\n')
PY
printf '%s\n' "$STUB_OUT"
STUB
chmod +x "$work/tanco"
TANCO=$work/tanco
ARGV_FILE=$work/argv
export ARGV_FILE

fails=0
check() {
  name=$1
  want=$2
  shift 2
  if "$@" >"$work/out" 2>&1; then got=0; else got=$?; fi
  if [ "$got" = "$want" ]; then
    echo "ok   $name"
  else
    echo "FAIL $name: status $got, expected $want"
    sed 's/^/     /' "$work/out"
    fails=1
  fi
}
check_argv() {
  name=$1
  shift
  printf '%s\n' "$@" > "$work/want"
  if cmp -s "$work/want" "$work/argv"; then
    echo "ok   $name"
  else
    echo "FAIL $name: tanco got these words:"
    sed 's/^/     /' "$work/argv"
    fails=1
  fi
}

export STUB_OUT

STUB_OUT='All 55 tests passed.'
check "a pass line is a success" 0 tanco_run x.org -- prog arg
check_argv "the -- form keeps each word" run -t x.org -- prog arg

STUB_OUT='All 1 tests passed.'
check "one passed test is a success" 0 tanco_run x.org -- prog

STUB_OUT='All 0 tests passed.'
check "zero tests are a failure" 1 tanco_run x.org -- prog

STUB_OUT='Test [io.data-stack] failed.'
check "a failed test is a failure" 1 tanco_run x.org -- prog

STUB_OUT='All tests in x.org passed.'
check "the summary line alone is a failure" 1 tanco_run x.org -- prog

STUB_OUT=''
check "no output is a failure" 1 tanco_run x.org -- prog

STUB_OUT='All 55 tests passed.'
check "a -c command is a success" 0 tanco_run x.org -c "prog file.txt"
check_argv "a -c command with two words stays one word" run -t x.org -c "prog file.txt"

check "a -c command with an option is a success" 0 tanco_run x.org -c "prog -l file.txt"
check_argv "a -c command with an option stays one word" run -t x.org -c "prog -l file.txt"

check "a -c command with a single quote is refused" 2 tanco_run x.org -c "prog 'a b'"

if [ "$fails" = 0 ]; then
  echo "All common.sh tests passed."
else
  exit 1
fi
