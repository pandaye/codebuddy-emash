#!/usr/bin/env bash
set -euo pipefail

ROOT="$(cd "$(dirname "$0")/.." && pwd)"
cd "$ROOT"

CORE_DIR="${EMASH_CORE_DIR:-}"
if [ -z "$CORE_DIR" ]; then
  if [ -d "$ROOT/../emash-core" ]; then
    CORE_DIR="$ROOT/../emash-core"
  else
    CORE_DIR=$(ls -d "$HOME/.emacs.d/elpa/emash-core"* 2>/dev/null | head -n 1 || true)
  fi
fi

if [ -z "$CORE_DIR" ] || [ ! -f "$CORE_DIR/emash-core.el" ]; then
  echo "FAIL: cannot locate emash-core (set EMASH_CORE_DIR)"
  exit 1
fi

FILES=(
  codebuddy-emash-acp.el
  codebuddy-emash-session.el
  codebuddy-emash.el
)

echo "==> 1. Byte-compile production modules (free-variable warnings fail)"
COMPILE_OUT=$(emacs -Q --batch -L "$CORE_DIR" -L "$ROOT" \
  --eval '(setq byte-compile-error-on-warn nil)' \
  -f batch-byte-compile "${FILES[@]}" 2>&1) || {
    echo "$COMPILE_OUT"
    rm -f "$ROOT"/*.elc
    exit 1
  }
echo "$COMPILE_OUT"
rm -f "$ROOT"/*.elc
if echo "$COMPILE_OUT" | grep -q "reference to free variable"; then
  echo "FAIL: reference to free variable detected"
  exit 1
fi

echo "==> 2. Clean load check (must be silent)"
LOAD_OUT=$(emacs -Q --batch -L "$CORE_DIR" -L "$ROOT" -l codebuddy-emash.el 2>&1)
if [ -n "$LOAD_OUT" ]; then
  echo "FAIL: clean load printed output:"
  echo "$LOAD_OUT"
  exit 1
fi

echo "==> 3. Run offline ERT unit tests"
emacs -Q --batch -L "$CORE_DIR" -L "$ROOT" -L "$ROOT/test" \
  -l test/codebuddy-emash-test.el \
  -f ert-run-tests-batch-and-exit

echo "==> ALL CHECKS PASSED"
