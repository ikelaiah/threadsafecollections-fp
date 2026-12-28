#!/usr/bin/env bash
set -euo pipefail
cd "$(dirname "$0")/../.."
extra=()
if [[ ${1:-} == fine ]]; then extra=(-dFineWidths); fi
mkdir -p build-temp
out=$(mktemp -d build-temp/reader-latency-XXXXXXXX)
echo "$out"
for version in rc branch; do
  ref=v1.0.1-rc.1
  if [[ $version == branch ]]; then ref=cd3c1eded677023bc7a6fabe276c64ac0306fbca; fi
  mkdir "$out/$version"
  git rev-parse "$ref^{commit}" > "$out/$version/revision"
  git archive "$ref" src | tar xf - -C "$out/$version"
  for key in integer string; do
    for mode in default adaptive; do
      dir="$out/$version/$key-$mode"
      mkdir "$dir"
      flags=("${extra[@]}")
      if [[ $mode == adaptive ]]; then flags+=(-dTSC_ADAPTIVE_DICTIONARY); fi
      if [[ $key == string ]]; then flags+=(-dStringKeys); fi
      fpc -B -O3 -XX "${flags[@]}" -Fu"$out/$version/src" -FU"$dir" -FE"$dir" benchmarks/reader-latency/Readers.pas >"$dir/build.log" || { tail -20 "$dir/build.log"; exit 1; }
    done
  done
  echo trial,key,mode,reserved,width,reader,elapsed_ns,started,completed,p50_ns,p95_ns,p99_ns,max_ns,gap_ns >"$out/$version.csv"
done
for trial in {0..14}; do
  versions='rc branch'
  if ((trial%2)); then versions='branch rc'; fi
  for mode in default adaptive; do
    for key in integer string; do
      for version in $versions; do
        timeout 120 "$out/$version/$key-$mode/Readers" "$trial" >>"$out/$version.csv"
      done
    done
  done
done
python3 benchmarks/reader-latency/report.py "$out" "${1:-full}" >"$out/results.md"
echo "Results in $out/results.md"
