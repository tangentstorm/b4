#!/bin/sh
# Tests for imp/common.sh and for ./test. Uses stubs in place of tanco
# and of the suites. No network.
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

# ./test with B4_KNOWN_FAILURES. A copy of ./test runs stub suites.
# The stub for a language fails when $STUB_FAIL lists that language.
mkdir -p "$work/repo/imp"
cp "$ROOT/test" "$work/repo/test"
for lang in pas js jlang lil c bend gd lean rs; do
  cat > "$work/repo/imp/test-$lang" <<STUB
if [ "\${1:-}" = "--list" ]; then echo b4; exit 0; fi
for bad in \${STUB_FAIL:-}; do
  if [ "\$bad" = "$lang" ]; then exit 1; fi
done
exit 0
STUB
done
run_test() {
  STUB_FAIL=$1 B4_KNOWN_FAILURES=$2 GITHUB_ACTIONS= sh "$work/repo/test" $3
}
check_out() {
  name=$1
  shift
  if grep -q "$@" "$work/out"; then
    echo "ok   $name"
  else
    echo "FAIL $name: no match for: $*"
    sed 's/^/     /' "$work/out"
    fails=1
  fi
}

check "all suites pass" 0 run_test "" "" ""
check "a failure fails the run" 1 run_test "lil" "" ""
check_out "a failure is reported" -x "FAILED lil"
check "a known failure does not fail the run" 0 run_test "lil gd" "jlang lil gd" ""
check_out "a known failure is reported" -x "KNOWN FAILURE lil"
check_out "the known failures are listed at the end" -x "Known failures: lil gd"
check "a failure that is not known fails the run" 1 run_test "lil js" "jlang lil gd" ""
check_out "the failure that is not known is reported" -x "FAILED js"
check_out "the known failure is still reported" -x "KNOWN FAILURE lil"
check "a known failure does not fail ./test -- suite" 0 run_test "gd" "gd" "-- b4"
check "a failure fails ./test -- suite" 1 run_test "gd" "" "-- b4"
check "a known failure still fails ./test LANG" 1 run_test "gd" "gd" "gd"

# imp/mm-sync-test.sh, on copies of the three files with one change each.
mm_copy() {
  rm -rf "$work/mm"
  mkdir -p "$work/mm/b4a" "$work/mm/imp/lean/B4"
  cp "$ROOT/b4a/mm.b4a" "$ROOT/b4a/mm.b4a.org" "$work/mm/b4a/"
  cp "$ROOT/imp/lean/B4/MM.lean" "$work/mm/imp/lean/B4/"
}
mm_sync() { sh "$ROOT/imp/mm-sync-test.sh" "$work/mm"; }
mm_copy
check "the copies of mm.b4a agree" 0 mm_sync
for file in b4a/mm.b4a b4a/mm.b4a.org imp/lean/B4/MM.lean; do
  mm_copy
  sed 's/lb 1C lt nt/lb 10 lt nt/' "$ROOT/$file" > "$work/mm/$file"
  check "a change in $file only is found" 1 mm_sync
done
mm_copy
: > "$work/mm/b4a/mm.b4a"
: > "$work/mm/b4a/mm.b4a.org"
check "files without code are a failure" 1 mm_sync

if [ "$fails" = 0 ]; then
  echo "All common.sh tests passed."
else
  exit 1
fi
