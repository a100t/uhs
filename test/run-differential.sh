#!/usr/bin/env bash
# Differential-test uhs0's native code against MicroHs. All artifacts stay in
# test/differential; a failing case retains its source, generated C, and logs.
set -uo pipefail

ROOT=$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)
SUITE="$ROOT/test/differential"
WORK="$SUITE/work"
REPORT="$SUITE/report.txt"
: "${MHSDIR:?Set MHSDIR to the MicroHs source directory}"
MHS=${MHS:-$MHSDIR/bin/mhs}
UHS0=${UHS0:-$ROOT/bin/uhs0}
CC=${CC:-cc}
PYTHON=${PYTHON:-python3}
TIMEOUT=${UHS_DIFF_TIMEOUT:-15}
SANITIZE=${UHS_DIFF_SANITIZE:-1}
export MHSDIR UHS_HOME="$ROOT"

if [[ ! -x $UHS0 ]]; then
  printf 'error: uhs0 is not executable: %s\n' "$UHS0" >&2
  exit 2
fi
if [[ ! -x $MHS ]]; then
  printf 'error: MicroHs is not executable: %s\n' "$MHS" >&2
  exit 2
fi
for tool in "$CC" "$PYTHON" timeout cmp diff; do
  if ! command -v "$tool" >/dev/null 2>&1; then
    printf 'error: required tool not found: %s\n' "$tool" >&2
    exit 2
  fi
done

rm -rf "$WORK"
mkdir -p "$WORK" || exit 2
if ! "$PYTHON" "$SUITE/generate.py" > "$WORK/generate.log" 2>&1; then
  printf 'error: structural case generation failed; see %s\n' "$WORK/generate.log" >&2
  exit 2
fi

: > "$REPORT"
printf 'uhs0/MicroHs differential report\n' >> "$REPORT"
printf 'uhs0: %s\nMicroHs: %s\nMHSDIR: %s\nsanitizers: %s\ntimeout: %ss\n\n' \
  "$UHS0" "$MHS" "$MHSDIR" "$SANITIZE" "$TIMEOUT" >> "$REPORT"

shopt -s nullglob
sources=("$SUITE"/cases/*.hs "$SUITE"/generated/*.hs)
selected=("$@")
passed=0
mismatches=0
errors=0
ran=0
declare -A seen=()

log_command() {
  local log=$1
  shift
  printf '%q ' "$@" >> "$log"
  printf '\n' >> "$log"
}

show_log() {
  local title=$1 file=$2
  printf '\n--- %s ---\n' "$title" >> "$REPORT"
  if [[ -s $file ]]; then
    while IFS= read -r line || [[ -n $line ]]; do
      printf '%s\n' "$line" >> "$REPORT"
    done < "$file"
  else
    printf '(empty)\n' >> "$REPORT"
  fi
}

record_failure() {
  local name=$1 reason=$2 src=$3 dir=$4
  mismatches=$((mismatches + 1))
  printf 'FAIL %s: %s\n' "$name" "$reason" | tee -a "$REPORT"
  printf 'source: %s\nartifacts: %s\nreproduce: %q %q\n' \
    "$src" "$dir" "$ROOT/test/run-differential.sh" "$name" >> "$REPORT"
}

for src in "${sources[@]}"; do
  file=${src##*/}
  name=${file%.hs}
  if [[ ${seen[$name]+yes} ]]; then
    printf 'error: duplicate case name: %s\n' "$name" >&2
    errors=$((errors + 1))
    continue
  fi
  seen[$name]=1
  if ((${#selected[@]})); then
    wanted=0
    for selection in "${selected[@]}"; do
      if [[ $selection == "$name" || $selection == "$file" ]]; then
        wanted=1
        break
      fi
    done
    ((wanted)) || continue
  fi
  ran=$((ran + 1))
  dir="$WORK/$name"
  mkdir -p "$dir" || exit 2
  commands="$dir/commands.log"
  : > "$commands"
  printf '%s\n' "$src" > "$dir/source.path"
  input="$SUITE/cases/$name.input"
  [[ -f $input ]] || input=/dev/null

  mhs_exe="$dir/mhs-$name"
  {
    printf 'MHSDIR=%q ' "$MHSDIR"
    printf '%q ' "$MHS" "$src" -o "$mhs_exe"
    printf '\n'
  } >> "$commands"
  "$MHS" "$src" -o "$mhs_exe" > "$dir/mhs-compile.log" 2>&1
  mhs_compile_status=$?
  if ((mhs_compile_status != 0)); then
    errors=$((errors + 1))
    printf 'ERROR %s: MicroHs could not compile the reference (exit %d)\n' \
      "$name" "$mhs_compile_status" | tee -a "$REPORT"
    printf 'source: %s\nartifacts: %s\n' "$src" "$dir" >> "$REPORT"
    show_log 'MicroHs compile output' "$dir/mhs-compile.log"
    continue
  fi

  cfile="$dir/$name.uhs.c"
  uhs_exe="$dir/uhs-$name"
  log_command "$commands" env "UHS_HOME=$ROOT" "$UHS0" --emit-c "$src" -o "$cfile"
  "$UHS0" --emit-c "$src" -o "$cfile" > "$dir/uhs-emit.log" 2>&1
  emit_status=$?
  if ((emit_status != 0)); then
    record_failure "$name" "uhs0 C emission failed (exit $emit_status)" "$src" "$dir"
    show_log 'uhs0 emission output' "$dir/uhs-emit.log"
    continue
  fi

  cc_flags=(-std=c99 -O1 -g -fno-omit-frame-pointer)
  if [[ $SANITIZE == 1 ]]; then
    cc_flags+=(-fsanitize=address,undefined -fno-sanitize-recover=all)
  fi
  log_command "$commands" "$CC" "${cc_flags[@]}" "$cfile" -o "$uhs_exe"
  "$CC" "${cc_flags[@]}" "$cfile" -o "$uhs_exe" > "$dir/cc.log" 2>&1
  cc_status=$?
  if ((cc_status != 0)); then
    record_failure "$name" "generated C compilation failed (exit $cc_status)" "$src" "$dir"
    show_log 'C compiler output' "$dir/cc.log"
    continue
  fi

  log_command "$commands" timeout "${TIMEOUT}s" "$mhs_exe" '<' "$input"
  timeout "${TIMEOUT}s" "$mhs_exe" < "$input" > "$dir/mhs.stdout" 2> "$dir/mhs.stderr"
  mhs_status=$?
  printf '%d\n' "$mhs_status" > "$dir/mhs.status"

  if [[ $SANITIZE == 1 ]]; then
    log_command "$commands" timeout "${TIMEOUT}s" env \
      ASAN_OPTIONS=detect_leaks=0:halt_on_error=1 \
      UBSAN_OPTIONS=halt_on_error=1:print_stacktrace=1 "$uhs_exe" '<' "$input"
    timeout "${TIMEOUT}s" env \
      ASAN_OPTIONS=detect_leaks=0:halt_on_error=1 \
      UBSAN_OPTIONS=halt_on_error=1:print_stacktrace=1 \
      "$uhs_exe" < "$input" > "$dir/uhs.stdout" 2> "$dir/uhs.stderr"
  else
    log_command "$commands" timeout "${TIMEOUT}s" "$uhs_exe" '<' "$input"
    timeout "${TIMEOUT}s" "$uhs_exe" < "$input" > "$dir/uhs.stdout" 2> "$dir/uhs.stderr"
  fi
  uhs_status=$?
  printf '%d\n' "$uhs_status" > "$dir/uhs.status"

  reasons=()
  ((mhs_status != 0)) && reasons+=("MicroHs exit $mhs_status")
  ((uhs_status != 0)) && reasons+=("uhs0 exit $uhs_status")
  if ((mhs_status != uhs_status)); then
    reasons+=("exit statuses differ ($mhs_status vs $uhs_status)")
  fi
  cmp -s "$dir/mhs.stdout" "$dir/uhs.stdout" || reasons+=("stdout differs")
  cmp -s "$dir/mhs.stderr" "$dir/uhs.stderr" || reasons+=("stderr differs")

  if ((${#reasons[@]})); then
    reason=$(IFS=', '; printf '%s' "${reasons[*]}")
    record_failure "$name" "$reason" "$src" "$dir"
    printf 'MicroHs exit: %d\nuhs0 exit: %d\n' "$mhs_status" "$uhs_status" >> "$REPORT"
    if ! cmp -s "$dir/mhs.stdout" "$dir/uhs.stdout"; then
      diff -u --label 'MicroHs stdout' --label 'uhs0 stdout' \
        "$dir/mhs.stdout" "$dir/uhs.stdout" > "$dir/stdout.diff"
      show_log 'stdout diff' "$dir/stdout.diff"
    fi
    show_log 'MicroHs stderr' "$dir/mhs.stderr"
    show_log 'uhs0 stderr' "$dir/uhs.stderr"
    printf '\n' >> "$REPORT"
  else
    passed=$((passed + 1))
    printf 'PASS %s\n' "$name"
  fi
done

if ((ran == 0)); then
  printf 'error: no matching differential cases\n' | tee -a "$REPORT" >&2
  errors=$((errors + 1))
fi
printf '\nSummary: %d passed, %d mismatches, %d harness/reference errors, %d run\n' \
  "$passed" "$mismatches" "$errors" "$ran" | tee -a "$REPORT"
printf 'Report: %s\nArtifacts: %s\n' "$REPORT" "$WORK"

if ((mismatches != 0 || errors != 0)); then
  exit 1
fi
exit 0
