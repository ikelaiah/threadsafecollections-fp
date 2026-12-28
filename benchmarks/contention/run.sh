#!/usr/bin/env bash
set -euo pipefail
cd "$(dirname "$0")/../.."
mkdir -p build-temp
out=$(mktemp -d build-temp/contention-XXXXXXXX)
echo "$out"
for key in integer string; do
  for mode in default adaptive; do
    dir="$out/$key-$mode"
    mkdir "$dir"
    flags=()
    if [[ $key == string ]]; then flags+=(-dStringKeys); fi
    if [[ $mode == adaptive ]]; then flags+=(-dTSC_ADAPTIVE_DICTIONARY); fi
    fpc -B -O3 -XX "${flags[@]}" -Fusrc -FU"$dir" -FE"$dir" benchmarks/contention/Insertion.pas > "$dir/build.log" || { tail -20 "$dir/build.log"; exit 1; }
  done
done
echo 'trial,key,mode,workers,reserved,width,operations,elapsed_ns' > "$out/batches.csv"
for trial in {0..12}; do
  modes='default adaptive'
  if ((trial%2)); then modes='adaptive default'; fi
  for mode in $modes; do
    for key in integer string; do
      timeout 90 "$out/$key-$mode/Insertion" "$trial" >> "$out/batches.csv"
    done
  done
done
