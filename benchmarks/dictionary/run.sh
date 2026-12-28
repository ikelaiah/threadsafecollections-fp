#!/usr/bin/env bash
set -euo pipefail
cd "$(dirname "$0")/../.."
mkdir -p build-temp
out=$(mktemp -d build-temp/scaling-XXXXXXXX)
echo "$out"
for key in integer string; do
  for mode in 0 1; do
    dir="$out/$key-$mode"
    mkdir "$dir"
    flags=()
    if [[ "$key" == string ]]; then flags+=(-dStringKeys); fi
    if [[ "$mode" == 1 ]]; then flags+=(-dTSC_ADAPTIVE_DICTIONARY); fi
    fpc -B -O3 -XX "${flags[@]}" -Fusrc -FU"$dir" -FE"$dir" benchmarks/dictionary/Scaling.pas > "$dir/build.log" || { tail -20 "$dir/build.log"; exit 1; }
  done
done
echo 'trial,key,map,job,workers,operations,elapsed_ns,empty_bytes,full_bytes' > "$out/raw.csv"
for trial in {0..5}; do
  for step in {0..3}; do
    mode=$(((trial+step)%4))
    for key in integer string; do
      binary=0
      if ((mode==1)); then binary=1; fi
      timeout 120 "$out/$key-$binary/Scaling" "$trial" "$mode" >> "$out/raw.csv"
    done
  done
done
python3 benchmarks/dictionary/report.py "$out/raw.csv" > "$out/results.md"
echo "Report: $out/results.md"
