#!/usr/bin/env bash
# What the generated code costs: for each workload, time and peak memory of
# a normal native build, and the counters of an LHC_STATS=1 build (heap
# allocations, refcount operations, thunks forced, unknown calls, steps left
# to the dynamic loop). The goal of the memory work is to drive the counters
# to zero.
#
#   tests/stats.sh [FILTER]     only workloads whose name contains FILTER
set -u
cd "$(dirname "$0")/.."
LHC=${LHC:-./target/release/lhc}
filter=${1:-}
out=$(mktemp -d)
trap 'rm -rf "$out"' EXIT
input='Ada
hello
quit
'

# name | source | arguments
workloads='
fib|bench/src/bin/fib.hs|30
sum|bench/src/bin/sum.hs|100000000
lists|bench/src/bin/lists.hs|10000000
strings-render|bench/src/bin/strings.hs|render 1000000
strings-words|bench/src/bin/strings.hs|words 1000000
pipe-filter|bench/src/bin/pipelines.hs|filter 1000000
pipe-zip|bench/src/bin/pipelines.hs|zip 1000000
pipe-iterate|bench/src/bin/pipelines.hs|iterate 1000000
pipe-maximum|bench/src/bin/pipelines.hs|maximum 1000000
pipe-chars|bench/src/bin/pipelines.hs|chars 1000000
pipe-anyall|bench/src/bin/pipelines.hs|anyall 1000000
pipe-sort|bench/src/bin/pipelines.hs|sort 1000000
list|examples/src/bin/list.hs|10000000
repeat|examples/src/bin/bench.hs|repeat 10000 1000
sharing|examples/src/bin/sharing.hs|200000
hello|examples/src/bin/hello.hs|
loops|examples/src/bin/loops.hs|x y
values|examples/src/bin/values.hs|x y
files|examples/src/bin/files.hs|x y
pat|examples/src/bin/pat.hs|
closed|examples/src/bin/closed.hs|1000 7
'

printf '%-15s %8s %9s %12s %10s %9s %11s %11s %9s %9s %6s\n' \
  workload time maxrss allocs alloc-MB peak-MB dup drop forced unknown dyn
echo "$workloads" | while IFS='|' read -r name src args; do
  [ -z "$name" ] && continue
  case "$name" in *"$filter"*) ;; *) continue ;; esac
  exe=$out/$name
  if ! "$LHC" build "$src" -o "$exe" >/dev/null 2>&1 \
    || ! LHC_STATS=1 "$LHC" build "$src" -o "$exe.stats" >/dev/null 2>&1; then
    printf '%-15s build failed\n' "$name"
    continue
  fi
  # shellcheck disable=SC2086
  t=$( { /usr/bin/time -f '%e %M' sh -c 'printf "%s" "$1" | "$2" $3 >/dev/null 2>&1' _ "$input" "$exe" "$args"; } 2>&1 | tail -1)
  # shellcheck disable=SC2086
  s=$(printf '%s' "$input" | "$exe.stats" $args 2>&1 >/dev/null | awk '
    /allocs/ {a=$2; am=substr($3,2)} /peak heap/ {pk=$3} /^  dup/ {d=$2}
    /^  drop/ {dr=$2} /forced/ {f=$3} /unknown/ {u=$3} /dynamic/ {dy=$3}
    END {print a+0, am+0, pk+0, d+0, dr+0, f+0, u+0, dy+0}')
  # shellcheck disable=SC2086
  set -- $t $s
  printf '%-15s %7ss %7sMB %12s %10s %9s %11s %11s %9s %9s %6s\n' \
    "$name" "$1" "$(($2 / 1024))" "$3" "$4" "$5" "$6" "$7" "$8" "$9" "${10}"
done
