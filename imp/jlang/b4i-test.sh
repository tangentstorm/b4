#!/bin/sh
# Tests for syntax that the J interpreter accepts and that the shared
# suites (b4-tests.org, b4h-tests.org) do not test. tanco removes '#'
# comments from the input, so the '# tests cannot be in a tanco file.
# Usage: sh imp/jlang/b4i-test.sh        (or: ./test jlang jlang)
set -eu
cd "$(dirname "$0")"
NL='
'
fails=0
# check NAME INPUT EXPECTED : give INPUT to b4i, compare the output
check() {
  got=$(printf '%s\n' "$2" | timeout -k 2 20 jconsole b4i.ijs 2>&1) || true
  if [ "$got" = "$3" ]; then
    echo "ok   $1"
  else
    echo "FAIL $1"
    echo "  expected: $3"
    echo "  actual:   $got"
    fails=1
  fi
}

# signed hex numbers
check neg-calc "-1 -7F 10 -A ad ?d /q" "ds: [-1 -7F 6]"
check neg-asm ":100 ls -3 lb -3 hl${NL}// ?d ?100x /q" \
  "ds: [-3 FD]${NL}99 FD 96 FD FF 00 00 00 00 00 00 00 00 00 00 00"
check minus-alone "- ?d /q" "what does \"-\" mean?${NL}ds: []"

# the character literal '# is not a comment
check hash-calc "'# ?d /q" "ds: [23]"
check hash-asm ":100 lb '# hl${NL}// ?d ?100x /q" \
  "ds: [23]${NL}96 23 FF 00 00 00 00 00 00 00 00 00 00 00 00 00"
check hash-twice "'# '# ?d # '# 5${NL}/q" "ds: [23 23]"

# a hash sign in other positions starts a comment
check comment-word "1 # 2${NL}?d /q" "ds: [1]"
check comment-after-space-char "1 ' # 2${NL}?d /q" "ds: [1 20]"
check comment-after-hash-char "3 '## 4${NL}?d /q" "ds: [3 23]"
check comment-in-word "5# 6${NL}?d /q" "ds: [5]"
check comment-asm ":100 c1 hl # c2${NL}?100x /q" \
  "C1 FF 00 00 00 00 00 00 00 00 00 00 00 00 00 00"

# empty lines and lines with only white space or a comment do nothing
TAB=$(printf '\t')
check empty-line "1${NL}${NL}2 ?d /q" "ds: [1 2]"
check empty-first-line "${NL}?d /q" "ds: []"
check space-line "1${NL}   ${NL}2 ?d /q" "ds: [1 2]"
check tab-line "1${NL}${TAB}${NL}2${TAB}?d /q" "ds: [1 2]"
check comment-line "1${NL}# note${NL}2 ?d /q" "ds: [1 2]"
check quote-line "1${NL}'${NL}?d /q" "ds: [1 20]"
check empty-line-asm ":100 c1${NL}${NL}: hl${NL}?100x /q" \
  "C1 FF 00 00 00 00 00 00 00 00 00 00 00 00 00 00"

if [ "$fails" = 0 ]; then
  echo "All b4i-test.sh tests passed."
fi
exit $fails
