#!/usr/bin/env bash
set -eu
cd "$(dirname "$0")"
out=$(mktemp -d)
trap 'rm -rf "$out"' EXIT
echo type,count,amount,back,trial,peek,calls,ns
for flag in -dNumbers -dWords; do
  fpc -B -O3 -XX "$flag" -Fu../../src -FU"$out" -FE"$out" Peek.pas >&2
  "$out/Peek"
done
