# UHS — development log (for future maintainers/models)

## Current build and verification

Compile `build.c` with a C99 compiler. `./build` compiles `bootstrap/uhs.c`
to `./uhs` (`./uhs.exe` on Windows). The default flags use a GCC-style
command line. No Make, Python or Haskell installation is needed for this
build or for bootstrapping the next seed.

```sh
cc -std=c99 build.c -o build
./build
./build smoke
./uhs test/e2e/Hello.hs -o hello
./uhs --emit-c test/e2e/Hello.hs -o hello.c
./uhs --no-opt --emit-c test/e2e/Hello.hs -o reference.c
```

The driver uses `CC` (a compiler path), defaulting to `cc` or `gcc` on Windows.
`--emit-c` produces standalone C (link with `-lm` on Unix). For repeated builds, run `./build runtime` once
and set `UHS_RTS_OBJECT` to the path of `uhs-rt.o` for the executable driver.
Alternatively `--emit-module` produces C to link with that object manually.
Rebuild the object when `rt/uhs.h`, `rt/rt.c`, `rt/platform.h` or the Unicode tables change. `UHS_HOME` overrides
the embedded runtime sources for development.

### Maintaining the seed

- `./build regen` starts from `bootstrap/uhs.c`. It compiles that file and
  then builds up to three self-emitted C generations in `bin/`. Two successive
  generations must match after CRLF normalization. `./build check` gates
  publication with 26 executions (including standalone Hello, tiny-heap GC
  and two optimization modes) and a diagnostic golden. `./build verify`
  additionally requires that the published seed already matches. Run
  `./build` after regeneration to rebuild the root executable.
- `./build sources` generates `bin/generated/Uhs/Runtime.hs` from `rt/`
  and the `lib/base/` manifest in `build.c`. UHS, GHC and MicroHs compile
  `src/Main.hs` directly. For GHC use `-isrc -ibin/generated`. For an optional
  independent MicroHs audit, `python bootstrap/stage0.py PATH_TO_MICROHS`
  builds `bin/uhs0` after the C driver is built. The driver alone suffices
  for upgrades. UHS searches the entry directory followed by `-iDIR` paths.
  `-XCPP`, `-I`, `-imacros` and `-D` use the configured C preprocessor.
  Use `--link FILE` for companion C sources or objects.

### Optional differential checks

- `python test/check.py ./uhs.exe --errors` runs diagnostic goldens. The optimized and `--no-opt`
  execution suites compile the runtime once per mode with `UHS_DEBUG_GC`
  and a 128-word starting heap. It needs Python and `mhs`; use `MHS_BASE` if
  the reference interpreter needs an explicit base package. The tested Windows
  command was `python test/check.py ./uhs.exe --stress-gc --split-runtime --base /haskell/MicroHs/generated/base.pkg` (repeat with `--no-opt`).
- `python test/parity.py ./uhs.exe --matrix --ghc PATH_TO_GHC` runs the independent
  differential suite. It tests both UHS modes against GHC -O2. Accepted
  programs run with GCC -O0, -O2, and -O2 with a 128-word initial heap and
  GC checks. Rejection tests require a diagnostic, not a crash. Error tests
  check exception markers; successful runs compare raw output and files in
  separate temporary directories. The default seed is 5589075. Reproduce a
  generated batch with `python test/parity.py ./uhs.exe Generated9100
  --seed 9100 --batches 1 --size 48 --matrix --ghc PATH_TO_GHC`. Sources and
  mismatches are retained under `test/bin/parity/`.
- `python test/hackage.py ./uhs.exe --ghc PATH_TO_GHC` runs application probes against **unmodified**
  `composition-1.0.2.1`, `split-0.2.5`, `primes-0.2.1.0` and `FloatingHex-0.5` source modules.
  `test/hackage.py` pins the archive SHA256s and extracts only specified
  regular files. Add `--offline` to reuse downloaded archives.
  This tests direct source imports, not Cabal dependency solving or Setup.hs.

### Verified on x86-64 Windows, MinGW GCC 16.1.0

The previous-seed bootstrap and `./build verify` reproduced the 6,119,581-byte
C seed. It passed `gcc -std=c99 -pedantic-errors -fsyntax-only bootstrap/uhs.c`.
All 79 frontend/renamer/type/Core unit tests and both direct runtime and ABI
tests passed. The C-built compiler passed 13 diagnostics, 82 optimized
programs and 81 unoptimized programs under GC stress. Only `Fusion` is
skipped without optimization: its largest range contains 2^64 elements.
GHC 9.8.4 agreed with this seed on 170 parity cases under the matrix
above and on the four Hackage probes under GC stress. The suite caught
incorrect prefix-minus binding, broken left sections, lossy Double output,
escaping and empty-list/tuple rendering errors, invalid entry types, invalid
negation and comparison/display of functions. This is finite coverage, not
a guarantee that every accepted Haskell program runs correctly.

The direct bootstrap removed the source rewriter and its private Prelude.
The six stateful passes share `Uhs.Pass`. Entry setup lives in `rt/uhs.h`;
short printable ASCII strings emit C literals. The C seed went from
12,598,253 to 8,060,591 bytes. `src/**/*.hs` went from 17,353 to 9,893
lines, of which 7,259 were a generated data copy. Counting handwritten
compiler and bootstrap code separately (`src`, `bootstrap/*.py`, the old
`bootstrap/Base.hs` and `test/embed-runtime.py`), 10,804 became 10,399.
The runtime, libraries and tests are outside those handwritten counts.

`Radix.hs` reads its input to test Float conversion at runtime. With the
literal `float2Double (double2Float 1.1)` GHC 9.8.4 printed `1.1` at -O2
and `1.100000023841858` at -O0; UHS retained the single-precision rounding
in both modes. The runtime-input version agrees across the tested builds.

### Comparing lazy strings with literals

`Emit` compares a `String` directly with literal data in guards and
Boolean results. It uses the same ASCII or counted scalar representation
as the string builder. `EGraph` can also compare `take n xs` with an
`n`-character literal without inspecting the tail after the prefix, and
turn `elem` and `notElem` on up to eight string literals into ordered
tests. The latter requires the library binding, primitive equality and
a variable as the shared search key. Rebuild the split runtime with
`./build runtime` for the new comparison entry points.

`LiteralOrder` covers operand order, lazy heads and tails, Unicode, NULs,
short-circuiting and fallbacks. The direct C test forces collection while
entering a character and checks that comparing a fully evaluated string
does not allocate. The GHC-built compiler reproduced the seed. Unmodified
Koka 3.2.2 passed the native, Node and diagnostic checks.

On identical sources, `3cb25c8` vs this compiler emitted 6,210,638 vs
6,130,847 module bytes and allocated 5,152,318,112 vs 4,666,400,296 bytes.
GC copied 5,804,686,440 vs 5,267,138,848 bytes in 259 vs 221 collections.
Three alternating runs per release compiler gave median self-emission
times of 43.974 vs 37.552 s and median peak working sets of 245.7 vs
245.4 MiB. The executable shrank from 4,793,856 to 4,727,808 bytes.

`LogLevels` at `z` used 61,953,312 vs 5,870,664 managed bytes and 29 vs
two collections. Twelve rotating runs including startup (old/new `-Os`,
GHC 9.8.4 `-O2`) gave medians of 122.51/57.85/51.27 ms. `LinePieces`
used 57,473,592 bytes in both UHS builds, with 351.17/349.07/113.63 ms
medians. All three builds agreed at `!`, `T` and `z` for both workloads.

### Batching already-constructed list cells (`3cb25c8`)

`rt/rt.c` now reserves space for up to 16 cons cells in append, eight
cells with separate delayed heads in map, and 256 cells in reverse. A
bounded scan stops at any tail that is not already a cons, including an
indirection. Filter still checks one item at a time. After a reservation
the runtime reloads the rooted source before copying fields. The direct C
test forces collection at the reservation, retains an interior mapped
head and checks that it is evaluated just once. `ReadySpines` covers lazy
exceptions, cyclic lists, Unicode and the batch boundaries. Rebuild the
split runtime with `./build runtime` to pick up the change.

Linking the same `2810a13` compiler module against the old and new
instrumented runtimes produced identical C for current sources. Managed
allocation fell from 5,586,838,928 to 5,125,724,304 bytes, reservations
from 154,944,664 to 134,881,549, and bytes copied by GC from 6,407,467,336
to 5,734,989,440. Three alternating runs of each release compiler gave
median self-emission times of 46.823 vs 45.735 s and median peak working
sets of 244.9 vs 246.0 MiB. The executable grew from 4,791,296 to 4,793,856
bytes. The GHC-built compiler reproduced the seed. Unmodified Koka 3.2.2
passed native, Node and diagnostic checks.

`LinePieces` at `z` used 67,080,192 vs 57,473,592 managed bytes and
1,875,371 vs 1,000,125 reservations. Less allocation does not guarantee
lower peak memory: at `T` the final semispace grew from 16 to 32 MiB and
GC copied 62,572,432 vs 79,042,624 bytes. `MergeSort` at `z` used 992,407
cells and 25,582,104 bytes in both builds. Twelve rotating runs at `z`,
including startup (old/new `-Os`, GHC 9.8.4 `-O2`), gave median times of
392.29/332.57/117.26 ms for `LinePieces` and 177.50/178.51/70.54 ms for
`MergeSort`. All three builds agreed at `!`, `T` and `z`.

### Strict library folds over lists (`2810a13`)

`Data.List.foldl'` with the identity list conversion can now use the same
map, filter and recursive producer rules as a proved strict loop. A shared
input stays shared. The runtime recognizes the exact machine `+`, `-` and
`*` closures on the first accepted item and keeps the accumulator unboxed.
For a strict scalar step, `ord` and `fromEnum` on an immediate character
can supply its code directly. The direct C test moves the list on every
update and checks that an overflowing intermediate never needs a box.

`LibraryFolds` exposed a bug in both modes: the expression
`foldl' (\_ x -> x) undefined [4]` returned 4. The library now demands
the seed before the first step.
A user-written loop that forces only its updates may discard the seed, so
fusion requires a known seed value or an operation demanding it first.
`FoldOrder` pins the order when two pure exceptions compete. GHC 9.8.4
printed 17,23,29,17 at `-O0` and 23,17,17,17 at `-O2`; both UHS modes
give the former. Single-fault cases are checked against GHC in the matrix.

`Index.nameHash` uses a strict fold over character codes. The bucket
calculation and full name comparisons are unchanged. For `--emit-module`
on identical current compiler sources, `1841f11` vs this version allocated
6,403,218,360 vs 5,586,191,600 bytes, copied 7,242,544,144 vs 6,401,969,136
bytes and made 298 vs 271 collections. Three alternating release runs
gave medians of 55.400 vs 46.948 s and 244.6 vs 244.4 MiB peak working
set. The compiler grew from 4,785,664 to 4,791,296 bytes; `src` contains
11,654 Haskell lines. The GHC-built compiler reproduced the seed. Koka
3.2.2 built unmodified and passed native, Node and diagnostic checks.

`ReadingTotals` at `z` went from 898,281 to 439,230 cells and 22,437,120
to 11,419,896 managed bytes. Medians across 12 rotating runs including
startup (module and runtime `-Os`) were 158.10 vs 100.14 ms; GHC 9.8.4
`-O2` took 61.80 ms. `Selection` retained the same generated code and
150,118 cells; medians were 48.49 vs 49.83 ms and GHC 50.80 ms. All
three builds agreed for each workload at `!`, `T` and `z`.

### Strict results of case expressions (`1841f11`)

When a caller demands a match result, `Core.convertMatch` passes that
demand to the selected body or successful guard. This lets the existing
scalar arithmetic pass keep intermediate `Int` values unboxed inside
that branch. Scrutinee handling and the success test for pattern guards
stay separate. `StrictArms` exercises skipped fields, guard fallback,
exceptions, overflow and comparisons up to the largest Unicode scalar.

`Emit` skips redundant evaluation of literals and scalar results. Small
integer literals use the same portable immediate range as deferred calls.
`UHS_TEST` compares two immediate characters as well as two immediate
integers when their tags agree. Rebuild the split runtime after updating
`rt/uhs.h`.

Against `33fc9a6`, with the module and runtime at `-Os`, 12 rotating runs
at `z` including startup gave medians of 257.22 to 168.05 ms for
`EditDistance` and 57.63 to 44.27 ms for `Packets`. GHC 9.8.4 `-O2` took
59.05 and 42.06 ms respectively. All three builds agreed at `!`, `T` and
`z`. Managed allocation stayed at 44,149,168 and 2,772,152 bytes respectively.

On identical sources the instrumented compilers emitted 6,177,199 vs
6,167,900 module bytes and allocated 6,394,624,224 vs 6,391,856,760 bytes.
One pair took 54.89 vs 56.45 s, with 244.9 vs 244.7 MiB peak working set.
The release compiler measured 4,785,664 bytes and `src` contains 11,637
Haskell lines. The GHC-built compiler reproduced the seed. Unmodified
Koka 3.2.2 passed the native, Node and diagnostic checks.

### Building prefixes onto lazy suffixes (`33fc9a6`)

The C backend passes the suffix of `"literal" ++ rest` straight to the
batched string builder. The ordinary `shows` entry also builds directly
onto a rooted suffix. Rebuild the split runtime for `uhs_prepend_string`
and `uhs_prepend_chars`. `EGraph` can use `shows` for a primitive `show`
followed by append, and replace the final `[]` of a visible prefix of up
to eight cons cells. It never follows a variable into a shared or cyclic
list. `AppendPrefixes` checks delayed exceptions, cyclic tails, NULs,
Unicode and custom renderers. The latter exposed a bug in both modes:
`shows` at a known instance now selects `showsPrec 0` even if the user
also supplied a distinct `show`. The C test verifies suffix identity
after moving collections across multiple reservations.

`Segments` at `z`, `b6740b8` vs this version: 410,272 to 322,432 cells,
8,875,424 to 6,884,384 managed bytes and 273,126 to 214,566 reservations.
Nine rotating samples including startup gave medians of 89.64 to 74.00 ms
with module and runtime at `-Os`. GHC 9.8.4 `-O2` took 58.48 ms. All three
builds agreed at `!`, `T` and `z`.

Instrumented self-emission on identical current sources allocated
6,588,885,152 vs 6,392,090,024 bytes, copied 7,507,624,592 vs 7,200,213,896
bytes and emitted 6,253,673 vs 6,175,429 module bytes. Peak working set
was 245.6 vs 244.9 MiB; one pair took 57.90 vs 56.02 s. The installed
compiler shrank from 4,803,584 to 4,785,152 bytes, with 11,621 Haskell
lines in `src`. The GHC-built compiler reproduced the seed. Koka 3.2.2
built unmodified and passed the native, Node and diagnostic checks.

### Folding packed bytes and text directly (`b6740b8`)

`EGraph` recognizes unshared applications of the native unpackers and
their exact aliases. Machine `Int` sums and products (including mapped
inputs) consume items from left to right and demand the `foldr` seed last.
Filtered counts, proved strict loops and the library `foldl'` with the
identity list conversion can also use packed inputs. A strict update can
ignore a mapped value, so the existing lazy step path remains available.

The runtime roots the view while a cursor reads its immutable block. A
byte slice can start inside a UTF-8 sequence; only text decodes scalars.
Byte reductions can look up a closed, call-free unary worker by exact
closure and result kind in a table of at most 64 entries. Rebuild the
split object with `./build runtime` for these entry points. `PackedFolds`
covers slices, Unicode boundaries, overflow, exceptions and shared lists.
The direct C test collects during callbacks and checks worker selection.
The GHC-built compiler reproduced the seed. Unmodified Koka 3.2.2 built,
ran the native and Node examples and rejected the broken annotation.

`ByteWindows` at `z`, `d46530d` vs this version: 2,462,494 to 30,178 cells,
59,133,920 to 758,336 managed bytes, 634,108 to 21,452 reservations, 28 to
zero collections. With module and runtime at `-Os`, 12 rotating runs
including process startup gave medians of 121.08 ms before, 52.44 ms with
the cursor alone and 18.78 ms with byte workers. GHC 9.8.4 `-O2` took
34.17 ms. All four builds agreed at `!`, `T` and `z`.

On identical current sources, instrumented self-emission allocated
6,603,399,560 bytes before and 6,574,870,400 after. Peak working set rose
from 244.4 to 245.3 MiB and elapsed time from 53.91 to 57.77 s in one pair.
The release compiler measured 4,803,584 bytes, 54.62 s and 244.2 MiB peak;
`src` contains 11,607 Haskell lines.

### Measuring rendered and packed values without building a list (`d46530d`)

`EGraph` can replace `length` applied to primitive `show`, `Text.unpack`
or `ByteString.unpack` with the corresponding size operation. It follows
exact aliases and offers a shared lazy size for up to eight producers in
a local group. If another use needs the list, the size thunk uses that
same list. User `Show` methods retain their own behavior. Rebuild the split
runtime for the new `shownLength` entry.

The runtime now shares one decimal conversion across scalar and nested
rendering, numeric character escapes and fused character counts. Tagged
and boxed Ints fit in a 20-byte stack buffer, including the sign of minBound.
`RenderedLengths` also exposed an invalid UTF-8 failure in both modes:
Char enumeration can cross the surrogate range. `Text.pack` now substitutes
U+FFFD there and counts scalars while encoding, so the cached length agrees
with unpacking. The regression includes custom Show, exceptions, escaping
lists and slices. The GHC-built compiler reproduced the C seed; the Koka
3.2.2 build, native, Node and diagnostic checks passed again.

`PageLines` at `z` fell from 898,032 cells / 20,844,112 bytes to 244,012 /
5,368,272. With both module and runtime built at `-Os`, seven-run medians
including startup were 98.34 ms at `e6b619b`, 72.69 ms with just the decimal
conversion and 55.90 ms with size fusion, versus GHC -O2 at 44.68 ms. All
three inputs agreed. The compiler grew to 4,775,936 bytes and 11,572 Haskell
lines. Self-emission took 57.72 s / 242.2 MiB peak in one run.

### Lower peak memory during C emission (`e6b619b`)

`Emit.emitModule` checks all entries before opening the output, then
`Main.writeProgram` writes the runtime and individual entries to one handle.
This avoids copying the whole C program through multiple lists of characters.
The driver passes the platform requirement directly. A compiler built with
GHC 9.8.4 reproduced the full seed. MicroHs reproduced standalone `Hello`
and split `Directories`. The diagnostics suite checks that a failed compile
preserves an existing output. A separate 129-argument function also triggered
the backend arity diagnostic without truncating the destination.

`uhs_prepend_units` reserves up to 256 cons cells together for native strings,
counted scalars, byte views and handle input. Each cell is independently
movable. The suffix stays rooted without forcing the next read. `StringChunks`
checks packed views, binary file contents, NULs, Unicode and handle lifetime;
the direct C test collects while holding interior suffixes at batch boundaries.

`python test/profile.py COMPILER test/e2e/Hello.hs test/e2e/ModuleGraph.hs
src/Main.hs --out bin/PROFILE` produced matching modules across revisions
on the same updated source tree. The self-module had 6,180,906 bytes on
Windows, 13,373 entries, 79,347 frame slots and a maximum of 106. Instrumented
`-Os -DUHS_STATS` compiler runs on that input:

| Compiler | Cells | Allocated bytes | Reservations | Peak live bytes at GC | Copied bytes | Peak MiB |
| --- | ---: | ---: | ---: | ---: | ---: | ---: |
| `c03d4d7` | 299,035,790 | 7,400,866,048 | 246,752,427 | 184,003,120 | 9,704,292,408 | 577.9 |
| Fragment writes only | 263,593,487 | 6,550,577,288 | 229,085,144 | 69,016,928 | 7,308,791,952 | 240.1 |
| With batched strings | 263,593,475 | 6,550,576,872 | 187,003,566 | 69,016,896 | 7,308,783,016 | 240.1 |

Uninstrumented self-emission took 91.99 s / 578.2 MiB before and 79.98 s /
240.5 MiB after in one pair of runs. Host load varied considerably. The
compiler grew from 4,759,040 to 4,760,576 bytes; `src` has 11,555 Haskell lines.
The unmodified Koka 3.2.2 build, native and JS runs and negative diagnostic
passed with fresh build directories.

Two new workloads use overlapping byte views and decimal line wrapping.
Standalone `-Os` builds at `z` kept the same allocation counts but reduced
reservations from 1,239,096 to 634,108 (`ByteWindows`) and 898,032 to 379,798
(`PageLines`). Seven-run medians in ms including startup, old/new/GHC -O2:
130.03/127.75/33.91 and 132.73/125.74/56.35. Both are still slower than GHC.

All 23 `test/stress.py` outputs matched GHC in the split-runtime run. UHS
had lower five-run medians on 16, including all eight local stress inputs.
GHC won both new workloads, edit distance, merge sort, packets, segments
and threshold. Split builds exclude the one-time runtime build. Standalone
builds of stress 2, merge sort and windowed took 11.23/11.28/8.40 s versus
4.23/5.08/3.74 s for GHC. `test/throughput.py` seed 49831 (seven samples)
matched GHC on all 21 generated programs and three inputs, with lower UHS
medians. Both UHS compilers used the same `-O2` runtime there, so identical
cell counts and executable sizes are expected; this doesn't measure batching.

### Recursive list producers feeding strict folds (`c03d4d7`)

`Fusion.producerFold` offers a scalar alternative for a directly consumed
recursive Int list. It threads an accumulator through the producer's stops,
skips and yields, with up to four map/filter stages. The worker check requires
total scalar transitions and verifies the demand order of nonliteral inputs
before unboxing them. Shared lists retain the normal entry. `ProducerFold`
checks reversed input order, skipped errors, sharing and multi-stage use.

With `test/throughput.py` seed 81359, seven samples and the same GCC -O2
runtime, all 21 programs matched GHC on three inputs. The three list cases
fell from 292,832 to 32 managed cells each. Median times in ms including
startup were 57.64/55.69/79.30 at `c929355`, 11.52/14.50/12.05 here and
54.19/50.14/56.44 with GHC 9.8.4 -O2. UHS had lower medians on all 21;
the other 18 allocation counts were unchanged.

All 21 split-runtime stress/workload programs matched GHC. UHS ran faster
on 17 five-run medians. GHC won on edit distance, merge sort, segments and
threshold. `Windowed` at `z` fell from 1,110,131 cells / 27,351,648 bytes
to 55 / 1,280. Its median was 14.4 ms vs 51.9 ms for GHC. The one-time
runtime build is excluded. The compiler grew to 4,759,040 bytes and 11,559
Haskell lines. Self-emission took 65.68 s / 577.8 MiB peak working set.

### Unboxed fold accumulators and Integer ranges (`c929355`)

Fused map/filter folds can select a closed binary Int worker once, on the
first accepted item. `Worker.foldOrder` requires a call-free, total step
that needs both operands and has a known evaluation order. The runtime
keeps the accumulator unboxed until the end. Empty and fully rejected
inputs do not enter the callback. Rebuild `uhs-rt.o` for the registration API.

`FoldWorkers` also exposed a type error in both modes for `[1..30::Integer]`.
Range inference now retains the element type through specialization. The
private `integerRange` helper uses Integer arithmetic for bounded and open
ranges, including negative and zero steps. `IntegerRanges` checks values
across the signed 64-bit boundaries alongside ordinary Int and Char ranges.

In `test/throughput.py` seed 50367, seven samples with the same GCC -O2
runtime, all 21 programs matched GHC. The list cases used 292,832–292,833
cells vs 378,277–396,733 at `db8a732`; medians fell from 69/83/74 ms to
53/58/68 ms. GHC still won these three at 47/52/60 ms. The other 18 UHS
programs had lower medians than GHC, including process startup.

All 20 split-runtime workloads matched GHC -O2. UHS ran faster on 16 of
the five-run medians, including all eight local stress programs. GHC won
on edit distance, merge sort, segments and selection. `Selection` at `z`
used 150,118 cells / 3,602,784 bytes vs 303,500 / 6,457,056 before; peak
live bytes at GC rose from 1,058,984 to 1,165,216. The reusable runtime's
build is excluded. Compiler size: 4,716,032 bytes. Self-emission: 61.43 s
and 571.0 MiB peak working set. `src` contains 11,446 Haskell lines.

### Strict consumers of mapped and filtered lists (`db8a732`)

`Fusion.strictFold` proves the step, seed and spine roles from equations or
a case expression, allowing different argument orders. `EGraph` can choose
to send the input directly to the reducer. The runtime delays mapped items,
does not evaluate the seed on skipped items and forces each step result
before observing the next cell. `FoldInputs` checks these properties and
fallbacks for lazy and reversed steps. Rebuild `uhs-rt.o` for the new calls.

`test/throughput.py` seed 37519, seven samples, same GCC -O2 runtime:
the three list programs fell from 676–683k to 397–400k managed cells and
88/114/94 ms at `095f722` to 82/83/64 ms. GHC 9.8.4 -O2 took 51/47/49 ms.
All 21 programs matched on three inputs. The other 18 ran faster than GHC
in this sample, which includes process startup.

The five-sample split-runtime stress run matched all 20 outputs, with 15
lower UHS medians. GHC ran edit distance, merge sort, segments, selection
and threshold faster. `Selection` used 303,500 cells / 6,457,056 bytes vs
478,695 / 10,661,736 before fusion. Input 8 was close (1.138 vs 1.235 s)
and has gone both ways. The one-time runtime build is excluded. Compiler:
4,695,040 bytes; self-emission: 59.55 s / 570.9 MiB peak; 11,392 Haskell
lines under `src`.

### Lazy list reservations (`095f722`)

Map, filter and append share a spine step. They and enumerations reserve
the cons and delayed fields together. Each node has its own header so
keeping one does not retain its neighbors. `UHS_STATS` distinguishes
logical cells from allocator reservations. `ListSpines` covers shared
tails, skipped exceptions, infinite inputs and extreme enumeration steps.

`Segments` at `z` used 273,189 reservations for 410,272 cells / 8,875,424
bytes vs 424,912 cells / 9,226,784 bytes at `459c28f`. Peak live bytes
observed at collection rose from 1,465,568 to 1,501,040. The direct runtime
test used 24,245 reservations for 44,271 cells with a 128-word initial heap.
This change removed 40 net lines of runtime C.

All 19 outputs matched in the five-sample split-runtime run. UHS ran
faster on 13. GHC won on stress input 8 (1.306 vs 1.322 s), edit distance,
merge sort, packets, segments and threshold. The compiler was 4,681,216
bytes. Self-emission took 60.79 s / 570.8 MiB peak. The C-only bootstrap,
independent GHC-built compiler and self-hosted compiler agreed on the seed.

### Runtime-selected arithmetic functions (`459c28f`)

`Worker.callbackPlan` handles monomorphic tail loops that carry Int
functions of one to four arguments. The entry inspects the function tags
without forcing them and accepts at most 64 closed, total scalar entries
from the live module. The loop can change the order of those functions.
Thunks, partial applications, captures and unknown targets use ordinary
application. `RuntimeFunctions` checks mixed arities, lazy and throwing
callbacks, partial applications, overflow and the fallback paths.

With `test/throughput.py --seed 27867 --samples 7` and the same -O2 runtime,
all 21 programs agreed on three inputs. The three runtime callback medians
changed from 139/152/118 ms at `d617621` to 20/30/15 ms (GHC: 77/76/67 ms).
Cells went from 805,760/536,693/101 to 39/39/20. Executables grew by 2,560
bytes each. The list programs still lost to GHC (96–119 vs 57–65 ms).

All 18 programs in the split-runtime stress run matched GHC -O2. `Transforms`
fell from 1,952,443 cells to 29. UHS ran faster on 14 of 18 five-run medians,
including the eight local stress inputs. GHC was faster on edit distance,
merge sort, packets and threshold. The separate runtime excludes its one-time
build. In a separate **standalone** run UHS compiled all six selected cases
more slowly and ran faster only on `Transforms`. Input 8 took 3.09 vs 1.21 s
standalone, compared with 1.18 vs 1.26 s split; the GCC flags differ. Compiler
size was 4,682,752 bytes; self-emission took 63.92 s and 572.3 MiB peak.

### Worker entry evaluation order (`d617621`)

`WorkerOrder` exposed a difference between UHS modes: the optimized entry
forced slot 1 first even when the first pattern tested slot 2. `entryOrder`
now uses the first unconditional test or result to order unboxing. When
several remaining slots could be next, use the ordinary entry until the
arguments are evaluated. This includes closed local workers with recursive
captures. Affine kernels load the tested counter before the accumulator.

Pure exceptions can be imprecise. With both inputs throwing, GHC 9.8.4
printed `22, 50005000, 11, 22` at -O0 and `11, 50005000, 11, 11` at -O2
on `CounterOrder` (one number per line). The e2e golden records the former
for both UHS modes. `WorkerOrder` separately agrees with GHC -O2. This
build measured 4,645,888 compiler bytes, 11,273 Haskell lines and 82.59 s /
570.3 MiB peak for self-emission. Retaining lazy entries costs some code:
the development run of input 7 grew from 194,048 to 199,680 bytes.

### Lazy data and constructor tests (`a4c5831`)

`UHS_PACK` allocates small, saturated, fully lazy constructors from rooted
frame slots. The fields are read **after** allocation in case GC moved
them. Demand analysis permits up to two layers of small products when
passing arguments. Strict fields and partial applications retain their
ordinary path. A leading constructor test can share an integer tag across
rows; field addresses still come from the rooted scrutinee after a guard.
`PackedData` exercises these paths under moving GC.

On the same Haskell sources, `757db1a` emitted 7,007,140 bytes of module C
in 13,450 entries, compared with 5,997,749 bytes in 12,983 entries here.
Self-emission peak working set fell from 592.3 to 570.9 MiB. The single
timings went the other way (69.39 vs 84.78 s); load varied. The compiler
is 4,635,136 bytes with 11,236 Haskell lines.

All nine selected split-runtime programs matched GHC. `Packets` at `z`
fell from 253,774 cells / 6,129,592 bytes to 126,894 / 2,772,152, though
peak live bytes observed at collection rose from 1,829,504 to 2,097,064.
The seven-run median was 57 ms vs GHC 73 ms. Edit distance (334 vs 79 ms),
merge sort (262 vs 109 ms) and input 8 (1.69 vs 1.52 s) were slower.

### Demand through local bindings (`757db1a`)

`Demand.prerequisite` follows a forced binding to the first value it needs
in a recursive group of at most eight bindings. It stops on cycles and
only peels simple expressions. Scalar regions can include `min` and `max`
where surrounding arithmetic fixes the type to Int. Generic saturated
calls use the normal ordering test and select the original rooted operand.
`DemandedLocals` checks lazy paths, exceptions, cycles, partial applications,
shadowing and non-Int comparisons. Four additional 40-expression batches
(seed 6417) passed the development matrix.

All 16 stress/workload programs matched GHC. The largest change compared
with `2e5c7ed` was `EditDistance`: 3,851,182 to 1,106,182 managed cells,
123,211,368 to 44,155,368 allocated bytes and 60 to 21 collections. In
the five-sample split-runtime run, edit distance, merge sort and threshold
still lost to GHC (255/209/71 ms vs 74/73/58 ms). Input 8 ran in 1.186 s
vs 1.299 s. Compilation timings varied widely, including a 60 s outlier
on input 4. Self-emission measured 71.84 s and 592.1 MiB working set;
the compiler was 4,654,592 bytes with 11,194 Haskell lines under `src`.

### Local liveness and short-circuit conditions (`2e5c7ed`)

After extraction, recursive let groups retain the bindings reachable from
the body, including strict checks introduced by desugaring. `&&`, `||` and
`not` in tests branch without allocating operand thunks. A final operand
can inherit tail position. Guarded predicates can follow already updated
arguments and call closed scalar reductions. A speculative local must be
total or be needed before the first decision. `PredicateDemand` and
`ShortCircuit` check skipped errors, lazy calls and strict dependencies.

On identical compiler sources `test/profile.py` measured 14,008 vs 13,332
entries and 80,624 vs 77,440 static root slots for `9133198` vs this build.
Peak working set fell from 656.4 to 589.7 MiB, self-emission took 96.06
vs 84.50 s, and the executable shrank from 4,725,760 to 4,630,016 bytes.

All 16 local stress/workload outputs matched GHC 9.8.4 -O2. With seven
samples and the prebuilt runtime, input 8 took 2.013 s vs GHC 2.120 s.
An earlier development run went the other way (1.286 vs 1.247 s). Host
load varied markedly. The larger change was allocation: 59,827,980 to
1,316,877 managed cells on input 8 and 3,009,360 to 262,316 on `Threshold`.
GHC was faster on `Threshold` (77 vs 109 ms), edit distance (68 vs 671 ms)
and merge sort (72 vs 172 ms). Probe allocations are cumulative, measured
separately from timings; the runtime's one-time build cost is excluded.

### Root slots shared across alternatives (`9133198`)

`Emit.disjoint` assigns mutually exclusive branches the same starting
temporary slot. Scrutinees, captured variables and results that outlive a
branch stay below it. `FrameReuse` checks escaping closures, failed guards
and nested patterns under moving GC. `test/profile.py` now reports static
root-frame capacities separately from observed process working sets.

On the same compiler sources, `99805cd` and this compiler both emitted
13,916 entries. The sum of their frame sizes fell from 93,972 to 80,058
words, and the largest entry fell from 1,326 to 106 words. The executable
shrank from 4,756,480 to 4,725,760 bytes. Peak self-emission working set
was similar (656.0 vs 656.1 MiB); the run took 56.15 vs 55.33 s.

### Direct branch emission (`99805cd`)

The emitter tests a Boolean once for `if` and guard expressions. When both
operands of a primitive comparison are tagged Int values it compares them
directly; all other inputs use ordinary runtime comparison. `BranchValues`
covers NaN, boxed integers, lists, lazy branches and shadowed `otherwise`.

With `test/throughput.py` seed 65029, seven samples, the same GCC -O2 runtime
and `79d8bfa` as baseline, callback medians fell from 75–89 to 53–69 ms
and list medians from 69–80 to 55–70 ms. All six were still slower than
GHC 9.8.4 -O2. The other 15 programs ran faster than GHC but had mixed
timings vs the baseline (8–15 ms including process startup). All 21
programs matched on three inputs, with unchanged UHS allocation counts.
The seed shrank by 136,685 bytes. `test/profile.py` measured a 4,756,480-byte
compiler, 11,038 Haskell lines and 67.85 s / 655.6 MiB peak self-emission.

### Scalar predicates (`79d8bfa`)

Monomorphic functions from Int arguments to Bool can now keep the result
as a bit inside the worker and return a normal constructor at the entry.
`ScalarPredicates` covers conditional demand, unused zero divisors, partial
application and recursion. The guarded path inspects argument tags without
forcing them. It permits checked division in executed comparisons, while
loop arguments and local values still need a proof of defined arithmetic.

With five samples and the prebuilt runtime, input 7 went from 14.46 s at
`247cd30` to 1.25 s (GHC -O2: 3.63 s) with unchanged allocation counts.
Input 8 still took 7.09 s vs 1.04 s for GHC. The C-built compiler measured
4,776,448 bytes; self-emission used 58.73 s and 660.8 MiB peak working set.

### Guarded division and nested loops (`247cd30`)

The worker checker propagates nonzero facts down both kinds of conditional
and through fall-through equations. Each iteration starts with no facts.
Runtime divisors require a proof on the path using them. The same signed
C99 division helper serves the boxed and unboxed entries. Strict workers
may now call other workers whose only recursion is a tail transfer, so the
native call graph stays acyclic. Binding groups can expose a prerequisite
before lowering a dependent strict binding.

`GuardedDivision` covers both signs, zero, skipped division, nested calls
and the loop back edge. Six more batches of 48 generated expressions
(seed 9170) passed the development parity matrix. `Quantize` at input `z`
went from 2,525,593 cells to 27 and 298 ms to 27 ms on the same split
runtime, compared to 56 ms for GHC. These short timings include startup.

`test/stress.py` with five samples, `--runtime uhs-rt.o --allocations`,
matched all 15 programs. Input 6 dropped from 135,000,222 cells at `88330de`
to 220 (5,216 bytes), running in 6.25 s vs GHC 8.70 s. Input 5 dropped
from 500,428 cells to 427. Four losses remain: 7 (14.46 vs 4.13 s),
8 (7.76 vs 1.11 s), edit distance (462 vs 43 ms) and merge sort (200 vs
59 ms). `test/profile.py` reported 10,982 Haskell lines, a 4,762,624-byte
compiler and 69.33 s / 659.8 MiB peak for `--emit-module` on `src/Main.hs`.

### Large-heap working set (`88330de`)

Above a 64 MiB semispace the collector grows by half and frees the
inactive space after copying. Small heaps keep both buffers and double on
growth. The allocator and OS determine how much physical memory is returned.
`UHS_STATS` adds maximum live bytes observed at collection and cumulative
bytes copied. Both counters stay zero if no collection ran. To exercise
large-heap behavior cheaply, compile the direct runtime test with
`-DUHS_DEBUG_GC -DUHS_HEAP_WORDS=128 -DUHS_LARGE_SPACE=1024` (units: words).

Relinking the same compiler module with the two instrumented runtimes and
emitting the same input produced identical C. Collections increased from
396 to 425 and final semispace capacity fell from 512 to 324 MiB. The new
runtime observed 207,750,496 live bytes at peak and copied 12,328,768,120
bytes in total. The standalone compiler measured 657.5 MiB peak vs 904.0
at `ec5add3`, with a time cost in these single runs (69.71 vs 57.45 s).

Full output matched on all 14 stress/workload programs. The same five
still lost to GHC. For local inputs 6, 7 and 8, three-run split-runtime
medians were 35.02/14.54/8.41 s vs 8.30/4.00/1.15 s for GHC 9.8.4 -O2.
Since `0a715cd` the new workers reduced managed cell counts on 6 from
165,000,223 to 135,000,222 and on 8 from 299,827,996 to 59,827,980.

### Static arguments and calls between workers (`ec5add3`)

`Static.hs` offers alternative entries for a known function or a closed
Int dictionary at a saturated call. It considers up to two variants per
function and 32 per program, with a 160-unit body limit. The original is
available to other users. `EGraph` selects terminal Int workers first, then
allows direct calls to those entries. `Worker` can also prove demand for
shared local values. For conditionally strict loops with total transitions,
the scalar entry checks for already-evaluated Int arguments and otherwise
executes the original lazy code. `InstanceCalls` and `WorkerCalls` exercise
different instantiations, unused arguments and changes of callback.

`test/throughput.py` seed 58423 with seven samples (same GCC -O2 runtime
for both revisions, including process startup) compared `0a715cd` to this
build and GHC 9.8.4 -O2. All 21 programs matched on three runtime inputs.
Ranges are medians in ms across three programs per family:

| Family | Old | New | GHC | Old → new cells |
| --- | ---: | ---: | ---: | ---: |
| Scalar helpers | 132–142 | 9.7–12.0 | 29–34 | 1,463,051–1,465,217 → 31–32 |
| Known callbacks | 32–38 | 9.9–14.0 | 27–29 | 219,411–219,633 → 30–32 |
| Concrete instances | 20–27 | 7.4–8.3 | 22–26 | 91,175–91,305 → 27–31 |

The original twelve programs retained their allocation counts. States and
local loops still beat GHC; changing callbacks and list pipelines still lost.
`test/profile.py` measured 10,950 Haskell lines, a 4,746,752-byte compiler,
and 57.45 s / **904.0 MiB** peak for self-emission. This is a working-set
regression from 644.2 MiB and needs investigation.

### Forwarded dictionaries and pair projections (`0a715cd`)

`Specialize` forwards a compiler-built context when both components come
from the same dictionary path. Repacking them at each recursive call grew
a chain of lazy projections. `LProject` follows nested `fst`/`snd` paths
from a variable and leaves the final field lazy. Calls through the field
can pass several arguments at once. `ContextProducts` checks reordered
constraints, partial and excess arguments, and lazy pairs.

`python test/stress.py ./uhs.exe --ghc PATH_TO_GHC --samples 3 --runtime uhs-rt.o --allocations`
matched GHC output on eight local stress inputs and six workloads. Medians
below include process startup. The one-time runtime build is excluded.
Allocated bytes are cumulative UHS heap traffic from a separate run.

| Input | UHS s | GHC -O2 s | UHS allocated bytes |
| --- | ---: | ---: | ---: |
| Stress 1 | 0.063 | 0.258 | 11,032 |
| Stress 2 | 0.587 | 3.934 | 26,528 |
| Stress 3 | 0.149 | 1.442 | 8,456 |
| Stress 4 | 0.863 | 1.198 | 32,009,176 |
| Stress 5 | 0.464 | 1.241 | 10,010,160 |
| Stress 6 | 41.707 | 8.654 | 3,800,005,264 |
| Stress 7 | 15.039 | 4.180 | 18,744,920 |
| Stress 8 | 52.202 | 1.093 | 7,315,871,832 |
| Branching | 0.016 | 0.052 | 320 |
| EditDistance | 0.459 | 0.044 | 123,211,368 |
| Exact | 0.126 | 0.331 | 8,004,920 |
| MergeSort | 0.179 | 0.047 | 25,582,128 |
| Shared | 0.011 | 0.091 | 936 |
| Streams | 0.017 | 0.073 | 816 |

Input 8 exceeded 900 s at `1082f1f`. Forwarding alone finished in 148 s
(one development run, 1,169,828,003 cells). Direct projection and vector
application reduced this to 299,827,996 cells. The remaining gap to GHC
is substantial. `test/profile.py` measured 10,727 Haskell lines in `src`,
a 4,648,448-byte compiler and 55.75 s / 644.2 MiB peak working set to emit
its own C module (7,070,366 bytes).

### Constructor elimination, local workers and deep evaluation (`1082f1f`)

`EGraph.unpack` removes a matched constructor when the first row demands
the scrutinee and every possible result selects a simple row. The producer
may contain Boolean decisions, but the rewrite may not copy a continuation.
It preserves the left-to-right strictness mask, including discarded fields.
The normal worker selector can then see the arithmetic across the old call.
We also retain closed local Int signatures from inference for worker selection.
`LocalNumbers` caught a separate overflow in both modes: two independent Num
variables now get separate dictionaries even when one defaults to Int.

The runtime's pending update stack now handles all seven binary Int
arithmetic primitives. A redundant `seq` before arithmetic that demands
the same operand first can use this stack too. `DeepDemand` tests long
chains, callback recursion, negative divisors and unused division by zero.
Koka 3.2.2 built from the unmodified checkout; native trees printed `42`,
Node printed `hello from Koka`, and the invalid program failed at (2,17).

`python test/throughput.py OLD ./uhs.exe --seed 82972 --samples 7 --ghc PATH_TO_GHC`
compared the compiler at `6cedbc3` with this build, using the same new GCC
`-O2` runtime for both. Median elapsed milliseconds including process startup,
input `z`; ranges cover the three generated programs in each family. Full
outputs also agreed for `!` and `A`. Cells are cumulative managed allocations
from separate instrumented runs, not peak memory.

| Family | Old ms | New ms | GHC -O2 ms | Old → new cells |
| --- | ---: | ---: | ---: | ---: |
| Constructor states | 103–135 | 11–12 | 32–33 | 886,853–1,245,733 → 31–32 |
| Local closures | 68–81 | 8–9 | 22–31 | 438,818–439,446 → 31–32 |
| Callbacks | 72–108 | 73–108 | 28–37 | 536,687–805,099 unchanged |
| Lists | 68–81 | 70–92 | 30–35 | 765,428–788,631 unchanged |

The six workers won on this sample; all six callback/list programs lost.
The new standalone `EditDistance` and `MergeSort` workloads also lost:
0.466/0.188 s vs GHC 0.048/0.049 s, medians of three runs at input `z`.
Standalone compilation was 4.88/4.78 s vs 2.17/2.13 s, executables
184,832/181,760 bytes vs 7,886,336/7,884,288 bytes.

Additional local stress inputs 6 and 7 matched GHC. With a prebuilt runtime
(one-time compilation excluded) they built in 2.29/2.77 s and ran in
54.74/17.51 s vs GHC 10.89/4.72 s. Separate allocation probes reported
3,800,005,264/18,744,920 bytes. Input 7 previously overflowed the Windows
stack. Input 8 exceeded the 900 s limit before output comparison.

`test/profile.py` reported 10,693 Haskell lines under `src`, a 4,642,816-byte
compiler, and 72.78 s / 644.0 MiB peak working set to emit the compiler
module (7,061,490 C bytes). `6cedbc3` used 55.89 s / 642.9 MiB in an earlier
run. Load varied substantially; compiler size and memory remain concerns.

### Earlier optimizer and measurements

`EGraph.hs` builds an acyclic equality graph over each application region in
renamed Core. It interns applications by the two child class IDs, keeps the
source expression as an option, and uses a local cost estimate for extraction.
It can inspect a losing child form to match a consumer. Inline depth is three;
templates must have a small binder-free body and may only duplicate atoms.
This is a bounded search, not exhaustive saturation. `Fusion.hs` proves
specific loop, tree and prefix-search shapes. Escaping tree producers use a
runtime check of the delayed application before taking the fused path.
`GraphRules` and `FusionFamilies` exercise alternate predicates, reductions,
empty ranges, sharing, shadowing, lazy arguments and fallback paths.

Windows x86-64, MinGW GCC 16.1.0 and GHC 9.8.4 `-O2`. These measurements are
local samples, not cross-machine predictions. `python test/stress.py ./uhs.exe
--ghc PATH_TO_GHC --samples 7` builds the two original sources under
`test/bin/stress/` and compares each run's full output. Add `--runtime uhs-rt.o`
after `./build runtime` for the split build. Each build is one sample; run
times are seven-run medians including process startup. Split timings exclude
the one-time runtime compilation. Both compilers use stripped executables.

| Source | Build mode | UHS / GHC build (s) | UHS / GHC run (s) | UHS bytes |
| --- | --- | ---: | ---: | ---: |
| stress_test.hs | standalone `-Os` | 3.765 / 2.115 | 0.1314 / 0.2864 | 181,248 |
| stress_test2.hs | standalone `-Os` | 5.647 / 2.454 | 1.3706 / 4.1795 | 190,976 |
| stress_test.hs | split `-O2` | 0.822 / 2.173 | 0.0647 / 0.2911 | 192,512 |
| stress_test2.hs | split `-O2` | 3.065 / 2.346 | 0.5967 / 4.0634 | 204,800 |

`python test/compare.py ./uhs.exe --ghc PATH_TO_GHC --samples 7` separately
reported the following median execution times (UHS / GHC in milliseconds):
Loop 104.5 / 102.0, Range 9.9 / 77.7, Tree 80.8 / 103.9, Records 8.1 / 21.2,
Patterns 8.4 / 22.2 and ModuleGraph 8.3 / 21.2. Tiny runs mostly measure
startup. Loop was slightly faster under GHC.

The C seed fell from 8,060,591 to 6,503,330 bytes. The stripped compiler
fell from 7,723,520 (`-O1`) to 4,395,008 bytes (`-Os`). The C build time
varied with load: the old seed took 230 s; the new one took 157–196 s.
`python test/profile.py ./uhs.exe test/e2e/Hello.hs test/e2e/ModuleGraph.hs
stress_test.hs stress_test2.hs src/Main.hs` measures only `--emit-module`,
including compiler startup. Comparing the previous and current executables
on the same sources, compiler self-emission was 72.7 / 54.3 s and estimated
peak working set was 1,203 / 646 MiB. Hello was 2.24 / 0.12 s. The new
collector skips completed indirections in heap fields while retaining
explicit C update roots. `src/` now has 9,953 Haskell lines; parser, renamer
and linker simplifications and moving the source Prelude into `lib/base/`
offset most of the new optimization code, but the total grew by 60 lines.

`src/Uhs/Worker.hs` then checks monomorphic Int functions for demand on all
returning paths. Eligible functions keep their ordinary boxed entry for
higher-order calls but execute on `uint64_t` slots. Tail calls update all
parameters in parallel; non-tail calls save scalar continuations on the
growable runtime stack. Workers make no Haskell heap allocations. Signed tests
use `uhs_bits_to_i64`, and arithmetic wraps modulo 2^64. A fused mapped sum
can call a unary worker directly without allocating elements or list cells.

`--no-opt` bypasses the graph and worker passes. In both modes the emitter
traces the closures reachable from `main`, preserves tags for pattern-only
constructors and shares one lazy constructor allocation helper.
Saturated calls use argument registers, explicit `seq` can avoid an update
thunk, and suspended `+`, `-`, `*` operations use GC-traced continuations.
`DeepArithmetic` checks both directions of lazy accumulator chains and boxed
overflow at depth 100,000. `ScalarEdges` tests stack growth, argument swaps,
and ranges at both Int bounds. Other recursive operations can still use C stack.

### Language and project tests

- `src/Uhs/Link.hs` checks imports, exports, aliases, cycles and module names.
  Records lower to ordinary constructors, selectors, matches and updates.
  Strict fields are forced when constructing the data. Bang and lazy patterns,
  lambda-case, block arguments and multi-way if have executable tests.
- `test/check.py` exercises the original `not-working/nbody.hs` and
  `not-working/mandelbrot.hs` when present. Run `python test/check.py ./uhs.exe
  nbody mandelbrot` for just those. Neither test needs GHC to compile or run.
  GHC 9.8.4 agreed at 0, 1000 and 10000 N-body steps. At Mandelbrot width
  256 all defined bytes matched. The source starts its byte counter at 1,
  leaving the last byte of each row unwritten. UHS zero-fills allocations;
  the independent raster oracle excludes those bytes.
- `Specialize.hs` resolves concrete Storable methods and constrained numeric
  uses after HM inference. `Kernel.hs` lowers strict, typed scalar loops to C.
  The runtime implements bounded foreign storage with collector-traced
  interior pointers, IORefs, channels and MVars. Tasks run cooperatively on
  one thread. This is a subset of the corresponding base libraries; `Word8`
  uses Int internally with byte conversion at storage, and `printf` supports
  a single floating point conversion.
- `System.IO` implements text and binary handles, scoped cleanup, strict
  `hGetContents'` and chunked lazy `hGetContents`. IO failures unwind to the
  current task's nearest catch; they are distinct from returning an `IOError`
  as a value. `Data.Typeable` supplies typeOf, TypeRep and cast for concrete
  types and simple explicit Typeable constraints. The nominal key includes
  the defining module even when the displayed type names are identical.
  `Control.Exception` supports typed throw, evaluate, throwIO, catch, try, catches/Handler,
  SomeException, toException/fromException and displayException. Tests cover
  same-named types in different modules, lazy payloads, rethrows, cleanup,
  native IO errors and handler ordering. A synchronous `throw` memoizes the
  exception in interrupted thunks. Runtime panics and asynchronous exceptions
  are outside this mechanism.
- `rt/platform.h` has Windows and POSIX host adapters. The Windows path
  passed `test/parity/{Processes,Directories}.hs` (the POSIX path has not
  been exercised here). Process tests use the test executable itself as
  child, replacing the environment, passing empty/quoted arguments, redirecting
  all three standard streams, and waiting twice. `proc` and `rawSystem` use
  OS process creation; only `system` uses shell syntax. Waiting blocks the
  cooperative scheduler. Pipes need to be drained before waiting if the child
  can fill them. Directory tests cover recursive creation, file size, path
  normalization, listing, metadata copying, modification times and deletion.
  File timestamps currently use signed 64-bit Unix nanoseconds. The API is
  partial; e.g. no arbitrary process working directory or UseHandle streams.
- `foreign import ccall` supports delayed IO calls with C int, double and
  borrowed NUL-terminated UTF-8 arguments, and void, scalar or copied CString
  results. Both Int and CInt use checked C int conversion at this boundary.
  `--link test/e2e/ForeignCalls.c test/e2e/ForeignCalls.hs -o calls` exercises
  this path. The Isocline bridge supports scoped synchronous callbacks;
  general callbacks and foreign exports are not supported.
- The compiler passes method evidence for selected single-parameter classes,
  including constrained list, tuple and unary constructor instances. Selected
  functions with one receiver, a list of receivers, or two arguments of the
  same class can forward hidden dictionaries across modules. Defaults are
  compiled where the class is defined and can be used by instances in other
  modules. Direct user-defined Eq/Ord/Show,
  derived Show for monomorphic data, simple call-stack propagation and
  higher-order uses have regression tests. Functor, Applicative, Monad,
  MonadFail, Alternative and MonadPlus support concrete unary and partially
  applied constructors. Linked do blocks use the same evidence as explicit
  binds. This is not general higher-kinded inference or a full class solver.
- Selected higher-kinded contexts carry tuples of method closures. Unary
  constructor variables, MonadTrans, superclass defaults, typed result-directed
  methods and local Read helpers are tested. `lib/base` holds source libraries
  embedded by `build.c`; run `./build sources` after editing them
  for a development build. The Set and Map subsets share a persistent AVL tree, with Ord
  evidence at the key type even through tuple and synonym signatures. Generated
  strict-last demand metadata lets the runtime reduce suitable right folds in
  constant C stack space. The runtime object must be rebuilt for this ABI.
- The ABI accepts up to 128 parameters/fields and uses 16-bit tag storage.
  Tuples support up to 62 elements. Strict fields past the first 32 use
  additional bitmap words. The direct ABI test reports `10100`.
  Rebuild any precompiled runtime object. The inserted source Prelude supplies
  list operations and Maybe; `-XNoImplicitPrelude` disables its implicit import.
  Num dictionaries support selected operations; user Integral constraints
  still specialize to Int. `Data.Ratio` distinguishes `Ratio Int` products
  from arbitrary-precision `Rational` arithmetic and uses cross products for
  ordering. Large decimal, hexadecimal and octal Integer expressions keep
  their spelling until conversion into traced base-2^32 storage. Patterns
  remain machine-sized. `fromRational` rounds an exact quotient once,
  including subnormals and ties. `Numeric` supports machine-Int base
  formatting, `GHC.Float` binary and decimal digits for nonnegative finite
  Double values plus scalar tests and Float/Double conversion.
- `FloatingHex-0.5` tests signed zero, subnormals, overflow, invalid input,
  and `runQ` on both `quoteExp` and `quotePat` from its upstream quasiquoter.
  The TH subset builds and inspects syntax and supports delayed IO in Q;
  it does not implement arbitrary compile-time splices. Read supports selected
  integers, booleans, strings and tuples, not the full Read grammar.
- Strict Text stores UTF-8 in GC-traced blocks; `encodeUtf8` shares the block
  with an immutable ByteString. Builders use lazy lists of packed chunks.
  The concrete Monoid operations cover lists, Text and ByteString. Simple
  Unicode case, whitespace and classification tables in `rt/unicode.h` were produced by
  `ghc -e main test/gen-chars.hs` with GHC 9.8.4. They do not implement
  multi-character case folding. ByteString slicing, strict binary file input,
  selected Char8 operations and validated decodeUtf8 are tested. These modules implement subsets of
  the packages, not a general package resolver.
- `python test/compare.py ./uhs.exe --ghc PATH_TO_GHC` builds the same
  sources with both compilers, checks the outputs and measures stripped file
  sizes and median execution including startup. UHS uses a prebuilt runtime;
  its one-time cost is reported separately. The six cases cover only a small
  subset of Haskell, not general parity with GHC.

### Koka 3.2.2 (39b4bec7327dbbcb2f83ce7aca5fe061931a4dc3)

`python test/koka.py KOKA ISO_PATH --probe Config` builds `test/projects/ConfigProbe.hs` against
the checkout's unmodified Platform.Config, Platform.Var, Platform.Runtime and
Platform.Console, linking its `cconsole.c`. Verified output: `koka.kk`, `2.5!`,
`True`. `--probe Printer` also compiles
the upstream Lib.Printer and links Isocline's real C implementation (tested
with v1.0.9). `lib/isocline` supplies the optional UHS terminal bindings.
Verified output: `Koka printer` and `packed text`. Neither target uses GHC.

`--probe Pretty` also compiles and
executes the unmodified Lib.PPrint, Common.ColorScheme and Common.Failure
modules. Its `test/projects/PrettyProbe.hs` exercises Doc comparison, Show,
constrained pretty printing, updates of a 30-field record and caught IO errors.
The output includes `Koka document`, `(ab, True)`, `True`, `caught by Koka`
and `[one, two]` from a local instance using Koka's own Pretty default.
Also verified with `PLATFORM_CPP="-DWINDOWS -D__GLASGOW_HASKELL__=706"`
to exercise the upstream MVar and typed exception branches.

`--probe Error` compiles and runs
`test/projects/ErrorProbe.hs` with the upstream Platform.Filetime, Common.File,
Common.Range, Common.Message and Common.Error dependencies. It extracts
`hello` from a source range, combines ranges, formats and catches the same
`demo/main.kk(1, 1): type error: incompatible types`, and reports `(42,1,17)`,
`(12,0,7)` and `1` for warnings, partial results, fallback and fail. The
separate `test/projects/FiletimeProbe.hs` built with `-XCPP -DWINDOWS
-D__GLASGOW_HASKELL__=706 -iKOKA/src/Platform/cpp` and run in a scratch
directory printed `86399999999999999`, `0.000000000001s`, `-0.000000000001s`,
`True`, `True`. No Koka source changes or GHC are needed to run these probes.

To reproduce the full `koka-plain` build from the UHS workspace, replace
`KOKA` and `ISO_PATH` with the Koka v3.2.2 and Isocline v1.0.9 checkouts:

```sh
./build
python test/hackage.py ./uhs.exe FloatingHex-0.5 --fetch-only
python test/koka.py KOKA ISO_PATH
./uhs-koka-plain.exe --version
./uhs-koka-plain.exe --sharedir=KOKA --builddir=test/bin/native --fstdalloc --ccopts=-Dmalloc_usable_size=_msize -e test/koka/trees.kk
./uhs-koka-plain.exe --sharedir=KOKA --builddir=test/bin/js --target=jsnode -e test/koka/hello.kk
./uhs-koka-plain.exe --sharedir=KOKA --builddir=test/bin/js --target=jsnode test/koka/broken.kk
```

The C-built UHS compiled upstream `src/Main/plain/Main.hs`, with
`bootstrap/koka-plain.h` supplying the Cabal version and variant macros.
`--version` reports 3.2.2. Native C and Node ran the two programs (`42` and
`hello from Koka`); the last command should fail with `string` versus `int`
at `broken.kk(2,17)`. The MinGW flags select the system allocator instead of
the optional mimalloc submodule and use the CRT's `_msize`. No edits to the
Koka checkout are required. Windows full builds reserve a 1 GiB stack;
256 MiB was insufficient. The integration script uses `-Os -s`.

`--probe Name`, `--probe Unique`, `--probe Types` and `--probe Core` run upstream component tests.
The probes exercise Common.Name's case-insensitive comparisons and round trip,
Unique/UniqueT state threading, type-variable substitution and type printing
(`(x : int) -> list<int>`), and Core.Core bottom-up and top-down rewrites
(`(True,True,False)`, `[4,5,8]`, `[4,5,8]`, `True`).

The explicit CPP value selects upstream's modern time implementation; the
pre-706 fallback has a missing `=` before `case t of` and no `showTimeDiff`.
This is a source compatibility switch, not a GHC dependency. `test/koka.py`
uses `bootstrap/alex.py` to compile the upstream byte grammar and original
actions into `test/bin/alex/Syntax/Lexer.hs`, outside the checkout. This
generator supports the unwrapped latin1 subset, not every Alex directive.
`--probe Lexer` exercised Koka's actual token and layout logic with nested
comments, raw/escaped strings, non-ASCII text, numeric literals beyond Int
and inserted braces. ByteString slices now share the traced source block.
Isocline's optional `lib/isocline/bridge.c` uses synchronous string callbacks,
with scoped IDs and moving-GC roots. The callback probe exercised nested
entry, release and a stale handle; the ReadLine probe read piped input.
`--probe Parse` ran the upstream parser on valid and malformed input, producing
`("example",1)` and `True`. An important full-build regression was term
substitution: `lookup` must use `Eq TName` (name only), even when the two
annotations differ. Structural equality left dangling identifiers in the
generated Koka C and JavaScript. `test/parity/KeyEquality.hs` isolates it.

### Earlier native benchmark sample

`test/compare.py`, GHC 9.8.4, Windows x86-64. Each build time is one sample;
the UHS column excludes the one-time 3153.8 ms runtime object build. Runtimes
are seven-run medians including process startup. Both compilers passed output
comparisons. File sizes are stripped executable bytes.

| Case | UHS/GHC build ms | UHS/GHC run ms | UHS/GHC bytes |
| --- | ---: | ---: | ---: |
| Loop | 331 / 3520 | 104.7 / 101.3 | 121856 / 7880192 |
| Range | 407 / 2312 | 10.4 / 96.9 | 121856 / 7880192 |
| Tree | 434 / 2227 | 85.4 / 114.5 | 121856 / 7880192 |
| Records | 674 / 2420 | 9.0 / 21.5 | 128512 / 7883264 |
| Patterns | 1110 / 2332 | 8.5 / 25.7 | 136704 / 7884800 |
| ModuleGraph | 590 / 2733 | 7.9 / 26.2 | 129024 / 7882752 |

### Integer worker benchmarks (earlier seed)

`python test/check.py ./uhs.exe IntLoop IntTree MapSum --bench --split-runtime`
checks golden results before timing seven runs per executable. Medians include
Windows process startup. The baseline is the previous self-hosted seed using
the same inputs, runtime linking mode and GCC `-O2`.

| Workload | Previous run (ms) | Current run (ms) | Previous module bytes | Current module bytes |
| --- | ---: | ---: | ---: | ---: |
| IntLoop: 1,000,000 strict iterations | 271.5 | 11.9 | 16,482 | 10,957 |
| IntTree: recursive Fibonacci, n=29 | 352.2 | 37.5 | 16,819 | 11,373 |
| MapSum: 500,000 mapped values | 107.9 | 11.9 | 16,520 | 11,446 |

GCC compilation is still the largest cost. Split C output also shrank for
Stress (23,223 bytes), Interpreter (71,395) and MorePrelude (170,651), but
their GCC times varied in both directions (1,361, 2,163 and 3,394 ms).

### Earlier split-runtime baseline

Median milliseconds from `python test/check.py ./uhs.exe --bench` and the
same command with `--split-runtime`. Three samples for emission and GCC
`-O2`, seven for execution. Split build times exclude the one-time object build.

| Program | Standalone emit | GCC | Run | Split emit | GCC + object | Run |
| --- | ---: | ---: | ---: | ---: | ---: | ---: |
| Stress | 130.8 | 2990.7 | 37.4 | 51.3 | 1519.5 | 46.3 |
| Interpreter | 205.9 | 3872.1 | 9.9 | 233.2 | 1852.7 | 14.6 |
| MorePrelude | 506.4 | 5507.2 | 10.1 | 436.5 | 3016.5 | 10.9 |

The remaining language gaps include package resolution, general type classes,
arbitrary-precision integers and type-directed display of empty lists.
The historical notes below describe earlier implementations and toolchains.

## Original project notes

Project: **uhs** — a self-hosting Haskell compiler that emits pure C99, with an
acyclic e-graph optimizer, STG-style codegen, rustc-style diagnostics, and
C-like compile times (module caching). Bootstrap toolchain: MicroHs (`mhs`
0.17.3.0; MHSDIR points at its source tree).

Goal (as specified by the user):
- Compiler written in Haskell, bootstraps via mhs, then self-hosts: the
  compiler compiled by itself, distributed as a single C99 file; only a C99
  compiler needed to rebuild.
- Output: portable C99, C-level runtime performance (STG→C like GHC<=4.x).
- Optimizations via acyclic e-graphs over a let-normalized Core DAG.
- Extremely fast compile times (per-module C output + cache).
- Extremely good error messages (rustc-style: spans, notes, help suggestions,
  error codes, colors).
- Reach MicroHs feature parity, then push toward modern Haskell as far as
  self-hosting allows.

## Environment facts
- mhs: `$MHSDIR/bin/mhs`.
  - IMPORTANT: pass module *file paths with extension* on the cmdline
    (e.g. `mhs Main.hs -o out`), or use `-iDIR` + bare module name; bare
    module-name lookup seems flaky outside cwd. Use `.hs` file paths.
  - `mhs FILE.hs -o exe` links runtime automatically. `mhs FILE.hs -o out.c`
    emits a C file of combinators (not what we want; that's mhs's backend).
- cc: gcc 13.3 (`cc` works). Linux x86_64.

## Architecture decisions (stable — don't change lightly)
- Runtime: `rt/rt.c` (C99), stop-the-world stop-and-copy GC, tagged pointers,
  info-table-per-closure-layout, chunked stacks, STG eval with direct jump to
  entry code, `main` entry from CAF.
- Codegen: one C function per STG closure/function; case = dispatch on tag;
  stack frames for case continuations; unboxed primitives via C ints/doubles.
- Core IR: let-normalized, lambda-lifted DAG of unique IDs; hash-consed into
  an acyclic e-graph (union-find e-classes); rewrites: inlining, beta/delta,
  case-of-constructor, case-of-case, let-float, constant folding, CSE, arith
  identities. Extraction = cheapest-node bottom-up.
- Base library: `lib/` written in uhs-Haskell, ALSO compilable by mhs (used
  only until uhs self-hosts; after that uhs compiles everything).
- Bootstrap: stage0 = mhs builds uhs; uhs builds uhs; diff outputs; fixpoint.

## Status log (append as work proceeds)

### Session 1
- [x] Environment verified: mhs works, gcc works.
- [x] mhs quirk: pass file paths WITH extension (`mhs Main.hs -o x`).
- [x] mhs error msgs already have spans (basic); rustc-style msgs are our job.
- [x] Design: "seam" bootstrap — compiler source imports only `IOops` +
      pure modules that exist in BOTH worlds: stage0 (mhs) uses
      `seam-mhs/IOops.hs` wrapping mhs System.IO; self-hosted uses
      `lib/IOops.hs` over our runtime. Pure code identical in both.
- [x] RUNTIME ABI v2.1 (pinned, see rt/rt.c + rt/uhs.h):
  - W = uintptr_t. Value encoding: bit0=0 -> heap pointer (or static info
    pointer), bit0=1 -> immediate: Int=(i<<2)|1, Char=(c<<2)|3. NULL=0
    means "hole", skipped by GC.
  - Node = [info*][fields...]. Info = {label-id entry, tag, size, arity,
    name}. Tags: 0 FWD, 1 DICT-record, 2.. con tags, 251 THUNK,
    252 BLACKHOLE, 253 PAP, 254 IND, 255 FUN(not at runtime).
  - One C `run()` loop per program with `switch(label)` dispatch (flat C
    stack, STG-VM style). Entries AND ret-labels are case ids.
  - Known call f a1..an: caller pushes [RET_site][arg_n ... arg_1] (RET
    at top, args below), dispatches f's entry id. Callee opens its spill
    frame (Sp -= m; zero), reads args at Sp[m+i], returns by
    label=Sp[m]; Sp+=m+1; caller then Sp+=n and reads rt->val.
  - FD(RET_site).nspills = n_args + m_callee_spills (combined bitmap).
    Walk descends from spBase: p=&RET; mark p-1..p-n; p -= n+1.
  - Case frames: [RET_c][k slots]; eval-of-value: label=Sp[k]; Sp+=k+1.
  - Eval-of-thunk: BH the node, push [RET_eval][0 slots], dispatch
    thunk entry; thunk pops its own frame; RET_eval re-reads the
    scrutinee and returns to the case frame.
  - Thunk update: NODE[1]=NODE[1]; NODE[0]=IND; NODE[1]=val (GC-safe
    intermediate states). BH = [info_bh] (size 0).
  - Every intermediate value crossing a potential GC lives in a frame
    slot (C locals are NOT GC roots). rt->node/val/ar/ar2 are roots.
  - Copying semi-space GC (Cheney scan), statics = registered CAF cells.
  - Over-saturation eliminated in Core (f a1..an extra -> let g = f a1..an
    in g extra). Under-saturation builds PAP. Unknown calls: eval-apply.
  - v1: whole-program single .c emission; per-module binary cache
    (.uhc) so re-emission skips recompilation; cc does the rest.
  - Later optimization: "leaf" fast path emitting plain C functions for
    eval-free bodies (selectors, arith, small combinators).
- [x] v1 prims: Int64 arith/cmp/bitops, Double arith/cmp, Char, seq,
      putChar/getChar/printInt/printStr, readFile/writeFile whole-file,
      getArgs, exit. Strings = [Char] lists; C helpers build/walk them.

### Next steps
- [x] rt/rt.c + rt/uhs.h + test/abi_test.c: ABI VALIDATED (prints 10100,
      sum [1..100]*2, exercises CAF/thunk/case/call/tailcall paths).
      Known-call args live in the callee-visible frame ABOVE the RET word:
      frame = [slots m][args n][RET]; return pops all at once:
      label = Sp[m+n]; Sp += m+n+1.
- [x] Lexer complete + validated (src/Uhs/Lex.hs):
      - two phases: lexRaw then addLayout (virtual { } ; via ctx stack
        CParen/CBrace/CLay indent/opener); openers where/let/do/of push
        indent = col of NEXT token (or empty {} if next is closer/braces);
        `in` pops until innermost let; line-start pops ind>c, VSemi at ind==c.
      - literals: escapes \n \^X \ESC-name \65 \o \x \& gaps; floats w/
        exponents; 0x/0o; underscore separators; qualified names merged.
      - DEBUG LESSONS: palt must keep FURTHEST error (position-prefixed
        messages + palt comparing them); mhs needs explicit Applicative
        instance; palts takes a LIST of alternatives.
- [x] Parser (src/Uhs/Parse.hs) + fixity (src/Uhs/Fixity.hs): supported t1
      constructs parse and resolve; regression suite covers tuples, guards,
      backtick operators, case alternatives, and do/where layout.
- [x] Executable transpiler v1: Ren/TypeCheck/Desugar/ClosureConvert/EmitC;
      generated programs run through the direct-C runtime with copying GC.
- [x] Single-file C99 output: --emit-c embeds uhs.h + rt.c + generated code;
      the result needs only a C99 compiler, not the project runtime files.
- [ ] EGraph optimizer, import resolver, type classes, full self-hosting.

### Frontend notes (for continuation)
- HsOpChain/PInfixChain are FLAT chains; Uhs.Fixity.resolveFixities
  (precedence climbing, user decls > defaults > infixl 9) turns them into
  HsInfixApp/PInfix trees. Called from Main after parseModule.
- Anonymous modules receive an implicit top-level layout block in addLayout,
  just like the explicit module `where` body. `where` closes an immediately
  enclosing implicit do block so it can attach to the surrounding alt/binding.
- Uhs.Ren.renameModule returns a renamed HsModule plus RenTable. Internal
  names start with NUL (impossible in source identifiers); free/qualified
  names remain unresolved until the import resolver. Handles recursive
  groups, shadowing, fresh pattern binders, let/where/case/do scopes, and
  duplicate binding diagnostics.
- Main runs lex -> parse -> fixity -> rename -> HM type inference -> Core
  desugar -> closure conversion -> direct C99 emission. Usage:
  `uhs0 INPUT.hs -o PROGRAM` and `uhs0 --emit-c INPUT.hs -o OUTPUT.c`.
  UHS_HOME optionally locates rt/ (default `.`). Compiler-produced .uhs.c
  files are standalone and include the runtime.
- Tests: `test/run-tests.sh` builds and runs all frontend/type/Core/runtime,
  feature, IO, GC/tail-call stress, and standalone-C tests.

### Direct-C backend notes (current emitter)
- Uhs.Emit emits one C entry per closure/constructor and a generated
  uhs_invoke dispatcher. Entries take (rt,node,argc,argv); runtime labels
  1..999 are builtins, generated labels start at 1000. Generic uhs_eval and
  uhs_apply implement IND/thunk update, FUN/PAP application, and IO actions.
- Every generated W temporary has a scoped UhsRoot; arguments/captures are
  copied into rooted slots before allocation. Static CAF thunks reserve an
  extra word for the eventual IND. Local thunks also reserve at least two
  words. Constructors have separate FUN and data info tables.
- Tail-position LApp nodes return a (tail_fn,tail_arg) request instead of a
  nested C call. uhs_apply trampolines these requests, so tail recursion uses
  constant C stack. Match/guard/let bodies propagate tail position.
- GC scans scoped roots, argument registers, tail-call registers, legacy
  stack frames, and static CAFs. Boxed Double payloads are not scanned.
  uhs_alloc grows the semispace and recollects when live data leaves too
  little room. Stress tests cover 100k tail calls and large lazy lists.
- HM checker supports functions, patterns, guards, let/where/case, tuples,
  lists, comprehensions, user data, signatures, and IO do blocks. Runtime
  builtins include arithmetic/comparison, higher-order combinators, lazy
  lists/enums, show/error, and delayed IO (print/string/char/getLine/getChar/
  return/bind/fmap).
- Backend v1 limits: single module/no import resolver; no type classes or
  constraint solving; non-variable pattern bindings rejected; max arity 8;
  record expressions and qualified operators remain unsupported; bang/tilde
  strictness is erased; Show/Eq are primitive rather than deriving-based;
  no EGraph optimizer or self-hosting yet.

### Legacy stack-codegen invariants learned from abi_test
1. Every intermediate value crossing a potential GC (alloc) must be in a
   frame slot or in rt->{node,val,ar,ar2}. C locals are not roots.
2. Alloc closures bottom-up when building multiple nodes: alloc child,
   store to frame slot, then alloc parent referencing the slot.
3. Entry: Sp -= m (zero-fill); copy args from Sp[m+i]; do NOT pop at
   entry. Return: label = Sp[m+n]; Sp += m+n+1.
4. FD(RET_site).nspills = n_args + m_callee_spills (bitmap relative to
   p=&RET slot: bit i-1 <-> slot p-i).
5. Case on already-evaluated value: label=Sp[k]; Sp += k+1 (k = case
   frame size, static per block).
6. Thunk entry: Sp -= m; copy NODE[1..]; BH; compute; return
   label = Sp[m], Sp += m+1. RET_eval body re-dispatches the case.
7. BH = [info_bh] size 0. Update order: NODE[0]=IND_info; NODE[1]=val.
   (Writing val first would expose stale fields to a GC in between.)

### Session 2 — reliability hardening, full-width Int, differential parity
- [x] **Alias-safe node access**: introduced `uhs_info_at` (memcpy-based) in rt/uhs.h and rt/rt.c; all generated guards, pattern matches, and double operations now use it. Removed unsafe direct pointer casts.
- [x] **Full-width boxed Int**: added `TAG_INT` (247) with 64-bit payload; `uhs_mk_int`, `uhs_is_int_value`, `uhs_int_value`. Immediate range unchanged (up to 61 bits on 64-bit). Arithmetic helpers (`uhs_int_add`, `uhs_int_sub`, `uhs_int_mul`, `uhs_int_quot`, `uhs_int_rem`, `uhs_int_div`, `uhs_int_mod`, `uhs_int_pow`) use `int64_t`/`uint64_t` with two's-complement wrapping and `memcpy` for bit-conversion. Division by zero and `INT64_MIN / -1` guarded.
- [x] **GC padding & static thunk registration**: `uhs_alloc` enforces minimum 2-word allocation; `uhs_node_words` pads copied/scanned nodes so forwarding pointers fit. `uhs_mk_nil` returns static `UHS_NIL`. `registerTop` now registers capture-free local `LThunk` nodes (CAFs) as GC roots, preventing premature collection of their indirections.
- [x] **Heap/stack/buffer overflow guards**: `uhs_alloc` checks `n > hpLim - hp`; stack checks in `uhs_stack_check`; `uhs_buf_grow` caps growth.
- [x] **Strict C sanity**: `-Wall -Wextra -pedantic` builds clean (only unused-label warnings). ASan/UBSan passes for Features, Stress, BigInt standalone binaries.
- [x] **Double formatting parity**: `show` for Double now matches MicroHs/GHC: scientific notation with `.0` before exponent, no leading `+` in exponent, no leading zeros in exponent (e.g., `1.0e20`, `1.5e-10`, `1.0e-5`).
- [x] **`min`/`max` NaN semantics**: fixed `L_MAX` to use `order <= 0 ? b : a` (matches Haskell's `if x <= y then y else x`). `L_MIN` already correct. Comparison ops treat NaN as unordered (order 2).
- [x] **Negative float literal parsing**: `(-1.0)` now parsed as `HsNegApp` (negation) instead of a right-section, fixing type error.
- [x] **Literal validation**: `validateLiterals` rejects integer literals outside `int64_t` range with a clear error.
- [x] **Durable differential testing**: added `test/differential/` with `Numeric.hs` (explicit Int/Double) and `Language.hs` (data types, laziness, higher-order, list combinators, guards, case, let). Harness `test/differential/run.sh` compiles with both uhs0 and MicroHs (`mhs -r`) and diffs output; integrated into `test/run-tests.sh`. Both tests pass.
- [x] **Full regression suite green**: `test/run-tests.sh` passes (frontend 14, renamer 12, type 39, core 9, ABI/runtime, e2e, IO, stress, standalone, sanitizer, differential).

Outstanding limitations (same as before):
- No import resolver / multiple modules.
- No type classes / constraint solving / deriving / records / qualified operators / fundeps.
- Non-variable pattern bindings rejected.
- Max arity 8.
- `Integer` is effectively 64-bit `Int`; arbitrary-precision integers not supported.
- No EGraph optimizer or self-hosting yet.

Next priorities:
1. Expand differential test coverage (more MicroHs base library functions: `take`, `drop`, `zip`, `zipWith`, `iterate`, `repeat`, `replicate`, `elem`, `notElem`, `maximum`, `minimum`, `lines`, `words`, `unlines`, `unwords`, `read`, etc.) and ensure parity.
2. Implement a minimal `Show` for lists (non-String) by recursively showing elements, to enable printing lists of Int etc. without type classes.
3. Continue reliability audit: fuzz runtime with random programs, verify GC never miscompiles.
4. Incrementally add language features toward MicroHs parity (imports, type classes, records) while preserving the no-miscompile guarantee.
