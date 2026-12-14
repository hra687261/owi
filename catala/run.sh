#!/bin/sh
# Compile a Catala test to C with clerk, then run owi on it.
# Usage: run.sh [smic|smic_bug] [extra owi options]   (from anywhere)
set -e
HERE=$(cd "$(dirname "$0")" && pwd)
OWI_REPO=$(cd "$HERE/.." && pwd)
T=$HERE/_targets/c

TEST=smic
case "$1" in smic | smic_bug) TEST=$1; shift ;; esac

cd "$HERE"
clerk build -b c "$TEST"

cd "$OWI_REPO"
dune exec -- owi c sym \
  -I "$HERE" -I "$T/libcatala" -I "$T/$TEST" \
  "$HERE/${TEST}_harness.c" \
  "$T/$TEST"/*.c \
  "$T"/libcatala/*.c \
  --workspace "$HERE/_owi" "$@"
