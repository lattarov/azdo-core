#!/usr/bin/env bash
# DEPS=doom takes the dependencies from Doom's build, DEPS=elpa installs them into .elpa/.
# Usage: [DEPS=doom|elpa] test/run.sh [test|compile|checkdoc] [buttercup args...]
set -euo pipefail

HERE="$(cd -- "$(dirname -- "${BASH_SOURCE[0]}")/.." &>/dev/null && pwd)"
EMACS="${EMACS:-emacs}"
DEPS="${DEPS:-doom}"
version="$("$EMACS" --batch -Q --eval '(princ emacs-version)' | cut -d. -f1,2)"

case "$DEPS" in
doom)
    EMACSDIR="${EMACSDIR:-$HOME/.config/emacs}"
    BUILD="${EMACSDIR}/.local/straight/build-${version}"
    [[ -d "$BUILD" ]] || {
        echo "run.sh: no Doom package build dir at $BUILD (try DEPS=elpa)" >&2
        exit 1
    }
    deps=()
    for dir in "$BUILD"/*/; do
        # the copy Doom built must not shadow this checkout
        [[ "$(basename "$dir")" == azdo-core ]] && continue
        deps+=(-L "${dir%/}")
    done
    ;;
elpa)
    ELPA_DIR="${ELPA_DIR:-$HERE/.elpa/$version}"
    "$EMACS" --batch -Q --eval "(progn
      (setq package-user-dir \"$ELPA_DIR\")
      (package-initialize)
      (dolist (pkg '(plz buttercup))
        (unless (package-installed-p pkg)
          (unless package-archive-contents (package-refresh-contents))
          (package-install pkg))))"
    deps=(--eval "(setq package-user-dir \"$ELPA_DIR\")" -f package-initialize)
    ;;
*)
    echo "run.sh: DEPS must be doom or elpa, not $DEPS" >&2
    exit 2
    ;;
esac

sandbox="$(mktemp -d)"
trap 'rm -rf "$sandbox"' EXIT

cmd="${1:-test}"
shift || true

common=(--batch -Q "${deps[@]}" -L "$HERE"
    --eval "(setq user-emacs-directory \"${sandbox}/\" azdo-core-az-program \"azdo-core-tests-must-not-run-az\")")

case "$cmd" in
test)
    "$EMACS" "${common[@]}" -L "$HERE/test" -l buttercup -f buttercup-run-discover "$HERE/test" "$@"
    ;;
compile)
    "$EMACS" "${common[@]}" \
        --eval '(setq byte-compile-error-on-warn t byte-compile-dest-file-function (lambda (f) (concat (file-name-sans-extension f) ".elc-sandbox")))' \
        -f batch-byte-compile "$HERE/azdo-core.el"
    rm -f "$HERE"/*.elc-sandbox
    ;;
checkdoc)
    "$EMACS" "${common[@]}" --eval "(require 'checkdoc)" --eval "
      (with-current-buffer (find-file-noselect \"$HERE/azdo-core.el\")
        (let ((checkdoc-diagnostic-buffer \"*cd*\"))
          (checkdoc-current-buffer t))
        (with-current-buffer (get-buffer-create \"*cd*\")
          (princ (buffer-string))
          (terpri)
          (goto-char (point-min))
          (when (re-search-forward \"^[^ \\n]+:[0-9]+: \" nil t)
            (kill-emacs 1))))"
    ;;
*)
    echo "usage: $0 [test|compile|checkdoc]" >&2
    exit 2
    ;;
esac
