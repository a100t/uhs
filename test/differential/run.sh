#!/bin/sh
# Differential test runner: compare uhs0 output with MicroHs (mhs -r)

set -eu

: "${MHSDIR:?Set MHSDIR to the MicroHs source directory}"
export MHSDIR
MHS="${MHS:-$MHSDIR/bin/mhs}"
UHS0="${UHS0:-./bin/uhs0}"

if [ ! -x "$UHS0" ]; then
  echo "uhs0 not found at $UHS0" >&2
  exit 1
fi

if [ ! -x "$MHS" ]; then
  echo "MicroHs not found at $MHS" >&2
  exit 1
fi

DIFF_DIR="test/bin/diff"
mkdir -p "$DIFF_DIR"

programs=0
cases=0

# Give each implementation the same input. Keep stderr visible so a failed
# compile, sanitizer finding or crash can't masquerade as matching output.
check_case() {
  fixture=$1
  input=/dev/null
  if [ -f "$fixture.in" ]; then input="$fixture.in"; fi
  result="$DIFF_DIR/${fixture##*/}"
  timeout 30 "$exe" < "$input" > "$result.uhs.out"
  case "$fixture" in
    test/programs/*) diff -u "$fixture.expected" "$result.uhs.out" ;;
  esac
  timeout 120 "$MHS" -C"$DIFF_DIR/mhs.cache" -r "$hs" < "$input" > "$result.mhs.out"
  diff -u "$result.mhs.out" "$result.uhs.out"
  if [ "${UHS_SANITIZE:-0}" = 1 ]; then
    ASAN_OPTIONS=detect_leaks=0 timeout 60 "$exe-san" < "$input" > "$result.san.out"
    diff -u "$result.mhs.out" "$result.san.out"
  fi
  cases=$((cases + 1))
}

for hs in test/differential/*.hs test/programs/*.hs; do
  base=$(basename "$hs" .hs)
  echo "Testing $base..."

  exe="$DIFF_DIR/$base-uhs"
  "$UHS0" "$hs" -o "$exe"
  if [ "${UHS_SANITIZE:-0}" = 1 ]; then
    cc -std=c99 -O1 -g -DUHS_DEBUG_GC -fsanitize=address,undefined \
      -fno-sanitize-recover=all -fno-omit-frame-pointer "$exe.uhs.c" -o "$exe-san"
  fi

  check_case "${hs%.hs}"
  for extra in "${hs%.hs}"-*.in; do
    if [ -f "$extra" ]; then check_case "${extra%.in}"; fi
  done
  programs=$((programs + 1))
done

echo "Differential tests: $programs programs, $cases cases passed"
