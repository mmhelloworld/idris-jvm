#!/usr/bin/env bash
# One-time setup of a Chez Scheme reference compiler for cross-backend
# comparisons (see README.md, "Comparing against the Chez backend").
#
# Builds a self-hosted Chez idris2 from plain UPSTREAM sources in a git
# worktree, with its own libraries. `typecheck-compare.sh` then has both
# compilers typecheck that same upstream source, and `build-compare.sh` times
# each compiler building itself.
#
# Usage: setup-chez.sh [-r ref] [dest-dir]
#   -r ref    upstream commit to build; default: the newest upstream commit
#             merged into HEAD, so that both compilers share a frontend
#   dest-dir  defaults to <repo>/../idris-jvm-chez-ref
#
# Requires: chezscheme (`brew install chezscheme` — the `chez` executable) and
# an `upstream` remote pointing at idris-lang/Idris2.
#
# Why not build this fork with Chez: its compiler sources have jvm-only
# `%foreign` specifiers, which fail at code generation. `make bootstrap` then
# leaves the checked-in bootstrap image (an old release) in build/exec, which
# runs fine and silently measures the wrong frontend.
set -uo pipefail

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
REPO_ROOT="$(cd "$SCRIPT_DIR/.." && pwd)"

REF=""
while getopts "r:h" opt; do
  case "$opt" in
    r) REF="$OPTARG" ;;
    h) sed -n '2,21p' "$0"; exit 0 ;;
    *) exit 2 ;;
  esac
done
shift $((OPTIND - 1))
DEST="${1:-$REPO_ROOT/../idris-jvm-chez-ref}"
SCHEME_EXE="${SCHEME:-chez}"

if ! command -v "$SCHEME_EXE" >/dev/null; then
  echo "error: chez scheme not found (looked for '$SCHEME_EXE'; brew install chezscheme, or set SCHEME)" >&2
  exit 1
fi

if [ -z "$REF" ]; then
  REF="$(git -C "$REPO_ROOT" merge-base HEAD upstream/main)" || {
    echo "error: no upstream/main; git remote add upstream https://github.com/idris-lang/Idris2 && git fetch upstream" >&2
    exit 1
  }
fi
SHA="$(git -C "$REPO_ROOT" rev-parse --verify "$REF^{commit}")" || exit 1

# the self-hosted compiler, as opposed to the bootstrap image
is_self_hosted() { [ -f "$DEST/build/exec/idris2_app/idris2.so" ] && "$DEST/build/exec/idris2" --version >/dev/null 2>&1; }

# the libraries and the support files that the reference needs to typecheck
# and to generate code
has_prefix() { ls "$DEST"/ref-prefix/idris2-*/support/chez/support.ss >/dev/null 2>&1; }

BOOTSTRAP=1
if [ -d "$DEST" ]; then
  if [ "$(git -C "$DEST" rev-parse HEAD 2>/dev/null)" = "$SHA" ] && is_self_hosted; then
    if has_prefix; then
      echo "Chez reference at $DEST is already at $SHA with a working compiler."
      exit 0
    fi
    BOOTSTRAP=0
  else
    echo "Updating existing worktree at $DEST to $SHA"
    git -C "$DEST" checkout --detach "$SHA" || exit 1
  fi
else
  echo "Creating worktree at $DEST @ $SHA"
  git -C "$REPO_ROOT" worktree add --detach "$DEST" "$SHA" || exit 1
fi

cd "$DEST" || exit 1
unset IDRIS2_PREFIX IDRIS2_PATH IDRIS2_INC_CGS IDRIS2_CG PREFIX

if [ "$BOOTSTRAP" = 1 ]; then
  rm -rf build libs/*/build bootstrap-build
  echo "== Bootstrapping with chez (log: $DEST/bootstrap.log)"
  make bootstrap SCHEME="$SCHEME_EXE" > bootstrap.log 2>&1 || {
    echo "error: bootstrap failed — see $DEST/bootstrap.log" >&2
    tail -20 bootstrap.log >&2
    exit 1
  }
  is_self_hosted || { echo "error: no self-hosted compiler in $DEST/build/exec" >&2; exit 1; }
fi

rm -rf ref-prefix
NAME_VERSION="idris2-$("$DEST/build/exec/idris2" --version | sed 's/.*version \([0-9.]*\).*/\1/')"
for lib in prelude base linear network contrib test; do
  dir="ref-prefix/$NAME_VERSION/$lib-${NAME_VERSION#idris2-}"
  mkdir -p "$dir"
  cp -R "libs/$lib/build/ttc/." "$dir/" || exit 1
done
# code generation reads support/chez from the prefix
make install-support PREFIX="$DEST/ref-prefix" > support-install.log 2>&1 || {
  echo "error: installing the support files failed — see $DEST/support-install.log" >&2
  exit 1
}

echo "== Done. Chez reference compiler:"
echo "   binary : $DEST/build/exec/idris2"
echo "   prefix : $DEST/ref-prefix   (pass as IDRIS2_PREFIX when running it)"
echo "   commit : $SHA"
echo
echo "Next: ./profiling/typecheck-compare.sh or ./profiling/build-compare.sh"
echo "      (they find this directory by default)"
