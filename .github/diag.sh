#!/bin/sh
# TEMPORARY. Remove before handoff.
# usage: diag.sh TANCO ORG 'shell command'   -- runs each test alone, prints failures
tanco=$1; org=$2; cmd=$3
names=$(python3 - "$org" <<'PY'
import re,sys
for l in open(sys.argv[1]):
    m=re.match(r'\*+ TEST (\S+)',l)
    if m: print(m.group(1))
PY
)
pass=0; fail=0
for n in $names; do
  out=$(timeout -k 2 30 "$tanco" run -t "$org" -c "'$cmd'" "$n" 2>&1 </dev/null)
  if echo "$out" | grep -q '^All 1 tests passed'; then pass=$((pass+1)); else fail=$((fail+1)); echo "---- FAIL $n"; echo "$out" | sed -n '/input given/,$p' | head -${DIAG_LINES:-14}; fi
done
echo "DIAG $org: $pass passed, $fail failed"
