#!/usr/bin/env bash
#
# Compiles iris-go's example projects with `iris go`, builds each with
# `go build`, runs it, and compares stdout with the expectation recorded in
# iris-go's examples/examples.txt. Output that differs only in the last digits
# of its numbers, by at most FLOAT_TOLERANCE relative (default 1e-12), passes
# as FLOAT and is reported: Go may fuse a multiply and an add into one rounding,
# and its math package rounds transcendental functions in its own way.
#
#   compiler-backend/go/scripts/run-examples.sh               # every example
#   compiler-backend/go/scripts/run-examples.sh Tco01 Array01 # selected examples
#   KEEP=1 ...                                                # keep generated Go
#   MODE=dev ...                                              # compile with --mode dev
#
# Environment: GOOGOO (compiler binary), MODE (dev or release, the default; a
# dev run skips the quality and size checks, whose baselines are release Go),
# EXAMPLES (iris-go/examples),
# GO_SUPPORT (an iris-go checkout), JOBS (parallel workers), GOEXPERIMENT
# (default simd).

set -uo pipefail

HERE="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
ROOT="$(cd "$HERE/../../.." && pwd)"
GOOGOO="${GOOGOO:-$ROOT/target/release/googoo}"
EXAMPLES="${EXAMPLES:-/Users/mark/Developer/iris-go/examples}"
GO_SUPPORT="${GO_SUPPORT:-/Users/mark/Developer/iris-go}"
# go-support scans strings sixteen bytes at a time with SIMD, an experiment
# in Go 1.27.0 (simd/archsimd) whose API may change in later releases.
export GOEXPERIMENT="${GOEXPERIMENT:-simd}"
JOBS="${JOBS:-8}"
MODE="${MODE:-release}"
FLOAT_TOLERANCE="${FLOAT_TOLERANCE:-1e-12}"
WORK="${WORK:-$(mktemp -d)}"
mkdir -p "$WORK"

run_one() {
  local line name entry kind expected
  eval "line=\"$1\""
  IFS='|' read -r name entry kind expected <<< "$line"
  expected="$(printf '%b' "$expected")"
  local project="$EXAMPLES/$name" out="$WORK/$name"
  mkdir -p "$out"
  cat > "$out/go.mod" <<GOMOD
module example.com/t

go 1.27.0

require github.com/i-am-the-slime/iris-go v0.0.0

replace github.com/i-am-the-slime/iris-go => $GO_SUPPORT
GOMOD
  local started finished
  started=$(perl -MTime::HiRes=time -e 'printf "%.0f", time*1000')
  if ! (cd "$project" && IRIS_GO_ANY_CENSUS=1 timeout 120 "$GOOGOO" go --mode "$MODE" --entry "$entry" "$out") >"$out/compile.log" 2>&1; then
    printf '%-26s %-8s %6s  %s\n' "$name" "COMPILE" "-" "$(grep -v '^go:' "$out/compile.log" | head -1 | cut -c1-150)"
    return 1
  fi
  finished=$(perl -MTime::HiRes=time -e 'printf "%.0f", time*1000')
  local elapsed=$((finished - started))
  if ! (cd "$out" && GOGC=400 go build -gcflags="all=-c=$(getconf _NPROCESSORS_ONLN) -dwarf=false" -ldflags=-w -o program . ) >"$out/build.log" 2>&1; then
    printf '%-26s %-8s %6s  %s\n' "$name" "GO" "$elapsed" "$(grep -m1 -v '^#' "$out/build.log" | cut -c1-150)"
    return 1
  fi
  local actual status
  actual="$(timeout "${EXAMPLE_TIMEOUT:-120}" "$out/program" 2>"$out/run.log")"
  status=$?
  if [ "$status" -eq 124 ]; then
    printf '%-26s %-8s %6s  no output within %ss\n' "$name" "TIMEOUT" "$elapsed" "${EXAMPLE_TIMEOUT:-120}"
    return 1
  fi
  if [ "$actual" != "$expected" ]; then
    printf '%s' "$expected" > "$out/expected.txt"
    printf '%s' "$actual" > "$out/actual.txt"
    local close
    if close="$(bun "$HERE/markgraf/float-close.ts" "$out/expected.txt" "$out/actual.txt" "$FLOAT_TOLERANCE")"; then
      printf '%-26s %-8s %6s  %s\n' "$name" "FLOAT" "$elapsed" "$close"
      return 0
    fi
    printf '%-26s %-8s %6s  got %s\n' "$name" "OUTPUT" "$elapsed" "$(printf '%s' "$actual" | tr '\n' '/' | cut -c1-120)"
    return 1
  fi
  printf '%-26s %-8s %6s\n' "$name" "PASS" "$elapsed"
}
export -f run_one
export GOOGOO MODE EXAMPLES GO_SUPPORT WORK EXAMPLE_TIMEOUT HERE FLOAT_TOLERANCE

manifest() {
  cat "$EXAMPLES/examples.txt"
}

selected() {
  if [ "$#" -eq 0 ]; then
    manifest
  else
    for name in "$@"; do manifest | grep -E "^$name\|"; done
  fi
}

selected "$@" > "$WORK/manifest.txt"
run_numbered() { run_one "$(sed -n "$1p" "$WORK/manifest.txt")"; }
export -f run_numbered
started=$(perl -MTime::HiRes=time -e 'printf "%.0f", time*1000')
seq 1 "$(wc -l < "$WORK/manifest.txt")" | xargs -P "$JOBS" -I{} bash -c 'run_numbered "$1"' _ {} | sort > "$WORK/results.txt"
finished=$(perl -MTime::HiRes=time -e 'printf "%.0f", time*1000')
cat "$WORK/results.txt"
passed=$(grep -c -E ' (PASS|FLOAT) ' "$WORK/results.txt")
close=$(grep -c ' FLOAT ' "$WORK/results.txt")
total=$(wc -l < "$WORK/results.txt" | tr -d ' ')
echo "passed $passed/$total ($close float-close) in $((finished - started)) ms (generated Go in $WORK)"
status=0
[ "$passed" = "$total" ] || status=1
if [ "$#" -eq 0 ] && [ "$MODE" = release ]; then
  echo
  "$HERE/quality.sh" examples "$WORK" || status=1
  echo
  "$HERE/source-size.sh" || status=1
fi
[ "${KEEP:-0}" = 1 ] || [ "$#" -gt 0 ] || rm -rf "$WORK"
exit "$status"
