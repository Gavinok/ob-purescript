#!/usr/bin/env bash
set -euo pipefail

ROOT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
VALIDATOR="$ROOT_DIR/scripts/validate-readme.el"

if [[ "${1:-}" == "--emacsclient" || "${OB_PURESCRIPT_USE_EMACSCLIENT:-}" == "1" ]]; then
  emacsclient --eval "
(progn
  (load \"$VALIDATOR\" nil t)
  (ob-purescript-ci-run))"
else
  emacs -Q --batch \
    -L "$ROOT_DIR" \
    -l "$VALIDATOR" \
    --eval '(princ (format "%S\n" (ob-purescript-ci-run)))'
fi
