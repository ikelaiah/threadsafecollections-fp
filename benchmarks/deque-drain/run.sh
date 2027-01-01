#!/usr/bin/env bash
set -eu
cd "$(dirname "$0")"
out=$(mktemp -d)
trap 'rm -rf "$out"' EXIT
echo type,limit,back,trial,native,ns
for flag in -dNumbers -dWords; do
  fpc -B -O3 -XX "$flag" -Fu../../src -FU"$out" -FE"$out" Drain.pas >&2
  "$out/Drain"
done
