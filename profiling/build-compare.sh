#!/usr/bin/env bash
# Interleaved JVM-vs-Chez timing of a full compiler build, split into
# typechecking and code generation.
#
# Usage: build-compare.sh [-r rounds] [-j jobs] [-s] [-l label]
#   -r rounds  number of (chez, jvm) pairs, default 2
#   -j jobs    typecheck workers of the JVM compiler (--jobs), default 1
#   -s         also typecheck Chez's sources with the JVM compiler, so that
#              one row compares the two on the same input
#   -l label   tag for the results directory
#
# Env:
#   CHEZ_REF_DIR  chez reference worktree (default: <repo>/../idris-jvm-chez-ref,
#                 create with ./profiling/setup-chez.sh)
#   JVM_PREFIX    IDRIS2_PREFIX for the JVM compiler (default: inherited)
#   JVM_IDRIS2    JVM compiler to measure (default: <repo>/build/exec/idris2)
#
# What is timed: each compiler runs `--build idris2.ipkg` on a pristine copy of
# its OWN sources. Chez builds the upstream commit it was built from, the JVM
# compiler builds HEAD of this repository (committed files only). The inputs
# differ: this fork has the JVM backend on top of the upstream modules, so the
# JVM compiler has more to do. The header of the log has the file counts.
# Code generation is everything after the last module is written: for Chez
# that includes the Scheme compiler, for the JVM writing the class files. CPU
# time includes the garbage collector and JIT threads of the JVM.
#
# Runs alternate (chez, jvm, ...) and each one starts from an empty build
# directory. The 1-minute load average is recorded before each run, and runs
# that start above LOAD_WARN (default 10) are flagged. See README.md.
set -uo pipefail

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
REPO_ROOT="$(cd "$SCRIPT_DIR/.." && pwd)"

ROUNDS=2
JOBS=1
SAME_INPUT=""
LABEL=""
while getopts "r:j:sl:h" opt; do
  case "$opt" in
    r) ROUNDS="$OPTARG" ;;
    j) JOBS="$OPTARG" ;;
    s) SAME_INPUT=1 ;;
    l) LABEL="$OPTARG" ;;
    h) sed -n '2,28p' "$0"; exit 0 ;;
    *) exit 2 ;;
  esac
done

CHEZ_REF_DIR="${CHEZ_REF_DIR:-$REPO_ROOT/../idris-jvm-chez-ref}"
JVM_IDRIS2="${JVM_IDRIS2:-$REPO_ROOT/build/exec/idris2}"
LOAD_WARN="${LOAD_WARN:-10}"

CHEZ_IDRIS2="$CHEZ_REF_DIR/build/exec/idris2"
# the builds run in other directories, so a relative path would not be found
case "$JVM_IDRIS2" in /*) ;; *) JVM_IDRIS2="$PWD/$JVM_IDRIS2" ;; esac
[ -x "$JVM_IDRIS2" ] || { echo "error: JVM compiler not found at $JVM_IDRIS2" >&2; exit 1; }
[ -x "$CHEZ_IDRIS2" ] || { echo "error: chez reference not found at $CHEZ_IDRIS2 (run ./profiling/setup-chez.sh)" >&2; exit 1; }

if [ ! -f "$CHEZ_REF_DIR/build/exec/idris2_app/idris2.so" ] \
    || ! ls "$CHEZ_REF_DIR"/ref-prefix/idris2-*/support/chez/support.ss >/dev/null 2>&1; then
  echo "error: $CHEZ_REF_DIR lacks a self-hosted compiler or its support files; re-run ./profiling/setup-chez.sh" >&2
  exit 1
fi

REPO_SHA="$(git -C "$REPO_ROOT" rev-parse HEAD)"
CHEZ_SHA="$(git -C "$CHEZ_REF_DIR" rev-parse HEAD)"
if ! git -C "$REPO_ROOT" merge-base --is-ancestor "$CHEZ_SHA" HEAD; then
  echo "warning: the chez reference (${CHEZ_SHA:0:9}) is not merged into HEAD, so the frontends differ." >&2
fi

# Older compilers have no --jobs, so pass it only when asked for
JOBS_FLAG=""
[ "$JOBS" = 1 ] || JOBS_FLAG="--jobs $JOBS"

JVM_VERSION="$("$JVM_IDRIS2" --version 2>&1 | head -1)"
TS="$(date +%Y%m%d-%H%M%S)"
RUN_DIR="$SCRIPT_DIR/results/$TS-$(git -C "$REPO_ROOT" rev-parse --short HEAD)-build-compare${LABEL:+-$LABEL}"
mkdir -p "$RUN_DIR"
WL="$SCRIPT_DIR/workloads"
"$SCRIPT_DIR/typecheck-workload.sh" "$WL/build-chez" "$CHEZ_SHA" >/dev/null || exit 1
"$SCRIPT_DIR/typecheck-workload.sh" "$WL/build-jvm" HEAD >/dev/null || exit 1
[ -z "$SAME_INPUT" ] || "$SCRIPT_DIR/typecheck-workload.sh" "$WL/jvm" "$CHEZ_SHA" >/dev/null || exit 1

modules() { find "$1/src" -name '*.idr' | wc -l | tr -d ' '; }
load1() { uptime | sed 's/.*load average[s]*: *//' | cut -d' ' -f1 | tr -d ,; }
AWAKE=""
command -v caffeinate >/dev/null && AWAKE="caffeinate -is"

# run_timed <label> <workload-dir> <command...>
# Prints "<label> typecheck <s> codegen <s> total <s> cpu <s>". The compiler
# output goes to <workload-dir>/last-run.log.
run_timed() {
  local label="$1" dir="$2"
  shift 2
  rm -rf "$dir/build"
  (cd "$dir" && python3 -c '
import glob, os, subprocess, sys, time
label, command = sys.argv[1], sys.argv[2:]
start = time.time()
with open("last-run.log", "w") as log:
    status = subprocess.call(command, stdin=subprocess.DEVNULL, stdout=log, stderr=subprocess.STDOUT)
total = time.time() - start
if status != 0:
    sys.stderr.write("".join(open("last-run.log", errors="replace").readlines()[-15:]))
    sys.exit("%s FAILED (exit %d), see %s/last-run.log" % (label, status, os.getcwd()))
# Typechecking ends when the last module is written. The output of the
# compiler cannot tell: Chez holds it back when it goes to a file.
written = [os.path.getmtime(f) for f in glob.glob("build/ttc/**/*.tt[cm]", recursive=True)]
typecheck = max(written) - start if written else total
times = os.times()
print("%-12s typecheck %6.1fs  codegen %5.1fs  total %6.1fs  cpu %6.1fs"
      % (label, typecheck, total - typecheck, total, times.children_user + times.children_system))
' "$label" "$@")
}

echo "Interleaved build comparison, $ROUNDS round(s). Results: $RUN_DIR"
{
  echo "# repo=$REPO_SHA chez-ref=$CHEZ_SHA rounds=$ROUNDS jvm-jobs=$JOBS date=$TS"
  echo "# source files: chez $(modules "$WL/build-chez"), jvm $(modules "$WL/build-jvm")"
  echo "# jvm: $JVM_VERSION, $(java -version 2>&1 | head -1)"
  echo "# chez: $(env -u IDRIS2_PREFIX "$CHEZ_IDRIS2" --version 2>&1 | head -1)"
  for i in $(seq 1 "$ROUNDS"); do
    for side in chez jvm ${SAME_INPUT:+jvm-same}; do
      L="$(load1)"
      FLAG=""
      awk -v l="$L" -v w="$LOAD_WARN" 'BEGIN{exit !(l>w)}' && FLAG="  # LOAD-POISONED? started at load $L"
      case "$side" in
        chez)
          OUT="$(run_timed "chez-$i" "$WL/build-chez" \
                 env -u IDRIS2_INC_CGS -u IDRIS2_PATH -u IDRIS2_CG IDRIS2_PREFIX="$CHEZ_REF_DIR/ref-prefix" \
                 $AWAKE "$CHEZ_IDRIS2" --build idris2.ipkg)" || exit 1 ;;
        jvm)
          OUT="$(run_timed "jvm-$i" "$WL/build-jvm" \
                 env -u IDRIS2_INC_CGS -u IDRIS2_PATH -u IDRIS2_CG ${JVM_PREFIX:+IDRIS2_PREFIX="$JVM_PREFIX"} \
                 $AWAKE "$JVM_IDRIS2" $JOBS_FLAG --build idris2.ipkg)" || exit 1 ;;
        jvm-same)
          OUT="$(run_timed "jvm-same-$i" "$WL/jvm" \
                 env -u IDRIS2_INC_CGS -u IDRIS2_PATH -u IDRIS2_CG ${JVM_PREFIX:+IDRIS2_PREFIX="$JVM_PREFIX"} \
                 $AWAKE "$JVM_IDRIS2" $JOBS_FLAG --typecheck idris2.ipkg)" || exit 1 ;;
      esac
      echo "$OUT  load $L$FLAG"
    done
  done
} | tee "$RUN_DIR/compare.log"
[ "${PIPESTATUS[0]}" = 0 ] || exit 1

# The fastest run of each side, and the JVM times relative to Chez
python3 - "$RUN_DIR/compare.log" > "$RUN_DIR/summary.md" <<'PY'
import re, sys
best = {}
header = []
for line in open(sys.argv[1]):
    if line.startswith("#"):
        header.append(line[1:].strip())
        continue
    m = re.match(r"(\S+)-\d+\s+typecheck\s+([\d.]+)s\s+codegen\s+([\d.]+)s\s+total\s+([\d.]+)s\s+cpu\s+([\d.]+)s", line)
    if m and "LOAD-POISONED" not in line:
        times = tuple(float(x) for x in m.groups()[1:])
        side = m.group(1)
        if side not in best or times[2] < best[side][2]:
            best[side] = times
names = {"chez": "Chez, own sources", "jvm": "JVM, own sources",
         "jvm-same": "JVM, Chez's sources (typecheck only)"}
print("| Fastest run | typecheck | codegen | total | cpu |")
print("|---|---:|---:|---:|---:|")
for side in ("chez", "jvm", "jvm-same"):
    if side in best:
        t = best[side]
        codegen = "" if side == "jvm-same" else "%.1fs" % t[1]
        print("| %s | %.1fs | %s | %.1fs | %.1fs |" % (names[side], t[0], codegen, t[2], t[3]))
if "chez" in best:
    c = best["chez"]
    for side in ("jvm", "jvm-same"):
        if side in best:
            t = best[side]
            codegen = "" if side == "jvm-same" else "%.2f" % (t[1] / c[1])
            total = "" if side == "jvm-same" else "%.2f" % (t[2] / c[2])
            name = "JVM / Chez" if side == "jvm" else "JVM / Chez, same sources"
            print("| %s | %.2f | %s | %s | |" % (name, t[0] / c[0], codegen, total))
print()
for line in header:
    print("- " + line)
PY

echo
echo "Summary (flagged runs are left out):"
sed 's/^/  /' "$RUN_DIR/summary.md"
