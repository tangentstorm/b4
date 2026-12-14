# Shared helpers for imp/test-*. ROOT is the repository root.

ensure_tanco() {
  if [ -n "${TANCO:-}" ]; then
    return 0
  fi
  tanco="$ROOT/.venv/bin/tanco"
  if [ ! -x "$tanco" ]; then
    echo "Installing tanco into .venv"
    if [ ! -x "$ROOT/.venv/bin/python" ]; then
      python3 -m venv --without-pip "$ROOT/.venv"
    fi
    if ! "$ROOT/.venv/bin/python" -m pip --version >/dev/null 2>&1; then
      curl -fsSL https://bootstrap.pypa.io/get-pip.py | "$ROOT/.venv/bin/python"
    fi
    "$ROOT/.venv/bin/python" -m pip install tanco
  fi
  TANCO=$tanco
  export TANCO
}

# tanco 0.4 exits 0 when a test fails, so require its success line.
# A run of zero tests is a failure: it means that no test was selected.
# Usage: tanco_run ORG [-- cmd args... | -c "shell command"]
tanco_run() {
  org=$1
  shift
  if [ "${1:-}" = "-c" ]; then
    # tanco joins its arguments with spaces and splits them again.
    # Quote the command, or its second word becomes a test name
    # and tanco runs zero tests.
    case ${2:-} in
      *"'"*)
        echo "tanco_run: a -c command must not contain a single quote" >&2
        return 2
        ;;
    esac
    set -- -c "'${2:-}'"
  fi
  log=$(mktemp)
  echo "== $org =="
  "$TANCO" run -t "$org" "$@" | tee "$log"
  if grep -q '^All [1-9][0-9]* tests passed\.$' "$log"; then
    rm -f "$log"
  else
    rm -f "$log"
    echo "tanco_run: $org did not report passed tests" >&2
    return 1
  fi
}
