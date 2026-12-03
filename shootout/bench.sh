#!/usr/bin/env bash
# lhc vs GHC on the same sources. Builds both packages with larch (this one
# with lhc, ghc/ with GHC -O2), checks that every program prints the same
# thing under both, then times them with hyperfine and records peak memory.
#
#   shootout/bench.sh [FILTER]     only workloads whose name contains FILTER
#
# Results: a markdown table on stdout and in target/shootout/results.md.
set -euo pipefail
cd "$(dirname "$0")"
root=$(cd .. && pwd)
export LHC=${LHC:-$root/target/release/lhc}
bin=$root/target/release
out=$root/target/shootout
data=$out/data
filter=${1:-}
runs=${RUNS:-5}
mkdir -p "$out" "$data"

[ -f "$data/text.txt" ] || python3 gen.py "$data" 1

(cd ghc && larch build --release)
larch build --release

# Compile time per program, from scratch (GHC hashes sources, so a forced
# recompile; larch's toolchain keeps a static libgmp outside GHC's own paths).
gmp=$(echo "$HOME"/.larch/toolchains/ghc-"$(ghc --numeric-version)"-*/larch-sys/static)
compile_time() { # name -> "lhc ghc" seconds
  /usr/bin/time -o "$out/t" -f %e "$LHC" build -i src "src/bin/$1.hs" -o "$out/cc.lhc" >/dev/null 2>&1
  local l; l=$(cat "$out/t")
  /usr/bin/time -o "$out/t" -f %e ghc -O2 -fforce-recomp -L"$gmp" -outputdir "$out/obj/$1" \
    "src/bin/$1.hs" -o "$out/cc.ghc" >/dev/null 2>&1
  echo "$l $(cat "$out/t")"
}

# name | arguments | standard input
workloads="
fib|38|/dev/null
collatz|3000000|/dev/null
primes|3000000|/dev/null
queens|12|/dev/null
mandel|1000|/dev/null
trees|20|/dev/null
trees-shared|18|/dev/null
wc||$data/text.txt
grep|quilo|$data/text.txt
rot13||$data/text.txt
wordfreq||$data/text.txt
csv||$data/access.csv
json||$data/data.json
bf||$data/prog.bf
"

{
  echo "| program | lhc | GHC -O2 | lhc / GHC | lhc RSS | GHC RSS | compile lhc | compile GHC | output |"
  echo "|---|---:|---:|---:|---:|---:|---:|---:|---|"
} | tee "$out/results.md"

echo "$workloads" | while IFS='|' read -r name args input; do
  [ -z "$name" ] && continue
  case "$name" in *"$filter"*) ;; *) continue ;; esac
  l=$bin/$name g=$bin/$name-ghc
  # shellcheck disable=SC2086
  same=same
  cmp -s <("$l" $args <"$input" 2>&1) <("$g" $args <"$input" 2>&1) || same=DIFFERENT
  # shellcheck disable=SC2086
  rss() { /usr/bin/time -f %M "$1" $args <"$input" 2>&1 >/dev/null | tail -1; }
  lr=$(rss "$l") gr=$(rss "$g")
  hyperfine -N --warmup 1 --runs "$runs" --input "$input" --export-json "$out/$name.json" \
    -n lhc "$l $args" -n ghc "$g $args" >/dev/null 2>&1
  read -r lc gc < <(compile_time "$name")
  read -r lt gt < <(python3 -c '
import json, sys
r = {x["command"]: x["mean"] for x in json.load(open(sys.argv[1]))["results"]}
print(r["lhc"], r["ghc"])' "$out/$name.json")
  python3 -c '
import sys
n, lt, gt, lr, gr, lc, gc, same = sys.argv[1:]
lt, gt = float(lt), float(gt)
f = lambda t: f"{t*1000:.0f} ms" if t < 10 else f"{t:.1f} s"
ratio = lt / gt
mark = "**" if ratio < 1 else ""
print(f"| {n} | {f(lt)} | {f(gt)} | {mark}{ratio:.2f}×{mark} | {int(lr)//1024} MB | {int(gr)//1024} MB | {lc} s | {gc} s | {same} |")
' "$name" "$lt" "$gt" "$lr" "$gr" "$lc" "$gc" "$same" | tee -a "$out/results.md"
done
