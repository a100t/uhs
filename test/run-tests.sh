#!/bin/sh
set -eu

: "${MHSDIR:?Set MHSDIR to the MicroHs source directory}"
export MHSDIR
MHS=${MHS:-$MHSDIR/bin/mhs}
mkdir -p bin test/bin

# Keep the runtime embedded in the relocatable compiler binary up to date.
./build sources

"$MHS" -isrc -ibin/generated src/Main.hs -o bin/uhs0
"$MHS" -isrc test/FrontendTests.hs -o test/bin/frontend-tests
"$MHS" -isrc test/RenTests.hs -o test/bin/ren-tests
"$MHS" -isrc test/TypeTests.hs -o test/bin/type-tests
"$MHS" -isrc test/CoreTests.hs -o test/bin/core-tests

cc -std=c99 -Wall -Wextra -pedantic test/abi_test.c rt/rt.c -o test/bin/abi_test -lm
cc -std=c99 -Wall -Wextra -pedantic test/runtime_direct_test.c rt/rt.c -o test/bin/runtime-direct-test -lm

./test/bin/frontend-tests
./test/bin/ren-tests
./test/bin/type-tests
./test/bin/core-tests
./test/bin/abi_test
./test/bin/runtime-direct-test
test/errors/run.sh

./bin/uhs0 test/e2e/Hello.hs -o test/bin/e2e-hello
./test/bin/e2e-hello > test/bin/hello.actual
diff -u test/e2e/Hello.expected test/bin/hello.actual

# A copied compiler must work without rt/ in its current directory.
mkdir -p test/bin/relocated
cp bin/uhs0 test/bin/relocated/uhs0
cp test/e2e/Hello.hs test/bin/relocated/Hello.hs
( cd test/bin/relocated && env -u UHS_HOME ./uhs0 Hello.hs -o hello && ./hello > hello.actual )
diff -u test/e2e/Hello.expected test/bin/relocated/hello.actual

./bin/uhs0 test/e2e/Features.hs -o test/bin/e2e-features
./test/bin/e2e-features > test/bin/features.actual
diff -u test/e2e/Features.expected test/bin/features.actual

./bin/uhs0 test/e2e/Stress.hs -o test/bin/e2e-stress
./test/bin/e2e-stress > test/bin/stress.actual
diff -u test/e2e/Stress.expected test/bin/stress.actual

./bin/uhs0 test/e2e/BigInt.hs -o test/bin/e2e-bigint
./test/bin/e2e-bigint > test/bin/bigint.actual
diff -u test/e2e/BigInt.expected test/bin/bigint.actual

./bin/uhs0 test/e2e/Input.hs -o test/bin/e2e-input
printf 'world\nZ' | ./test/bin/e2e-input > test/bin/input.actual
diff -u test/e2e/Input.expected test/bin/input.actual

./bin/uhs0 --emit-c test/e2e/Features.hs -o test/bin/features-standalone.c
cc -std=c99 -O2 test/bin/features-standalone.c -o test/bin/features-standalone
./test/bin/features-standalone > test/bin/standalone.actual
diff -u test/e2e/Features.expected test/bin/standalone.actual

for name in Features Stress BigInt; do
  ./bin/uhs0 --emit-c test/e2e/$name.hs -o test/bin/$name-sanitize.c
  cc -std=c99 -O1 -g -fsanitize=address,undefined -fno-omit-frame-pointer \
    test/bin/$name-sanitize.c -o test/bin/$name-sanitize
  ASAN_OPTIONS=detect_leaks=0 ./test/bin/$name-sanitize > test/bin/$name-sanitize.actual
  diff -u test/e2e/$name.expected test/bin/$name-sanitize.actual
done

# Differential tests against MicroHs, including ASan/UBSan builds.
UHS_SANITIZE=1 test/differential/run.sh

printf '%s\n' 'all tests passed'
