#!/bin/sh
set -eu

for name in TypeMismatch UnboundName ParseError NoMain; do
  output="test/bin/error-$name"
  actual="test/bin/$name.diagnostic"
  if ./bin/uhs0 "test/errors/$name.hs" -o "$output" > "$actual" 2>&1; then
    echo "expected $name to fail" >&2
    exit 1
  fi
  diff -u "test/errors/$name.expected" "$actual"
done

printf '%s\n' 'diagnostic tests: 4 passed'
