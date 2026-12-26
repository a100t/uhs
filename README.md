# UHS

UHS is a self-hosting Haskell compiler that emits C99. The release artifact
is **`bootstrap/uhs.c`**. It includes the compiler, runtime and library.
Build from the repository root with a C99 toolchain:

```sh
cc -std=c99 build.c -o build
./build
./build smoke
./uhs test/e2e/Hello.hs -o hello
./hello
```

On Windows use `gcc -std=c99 build.c -o build.exe`, then `./build.exe`.
The driver assumes GCC-style command lines and the host's Windows or POSIX
APIs. `CC`, `CFLAGS`, `STACK_FLAGS` and `LDLIBS` override its defaults.
To use only the distributed C file on Unix: `cc -std=c99 -Os uhs.c -lm -o uhs`.
With MinGW use `gcc -std=c99 -Os -s -Wl,--stack,1073741824 uhs.c -o uhs.exe`.

`--emit-c` stops before the C compiler. `--no-opt` skips the optional
optimizations. For repeated builds run `./build runtime` once, then set
`UHS_RTS_OBJECT` to the absolute path of `uhs-rt.o`. Rebuild that object
after runtime changes. Standalone builds use `-Os`; the separate-object
path uses `-O2` for the program.

## Read one program through the compiler

Start in [`src/Main.hs`](src/Main.hs) at `compileFile`. Follow `main` from
[`Hello.hs`](test/e2e/Hello.hs) through these calls. Paths below are relative
to `src/Uhs/`.

| Call | What to look for |
| --- | --- |
| `parseSource` | `Lex.hs` inserts layout tokens. `Parse.hs` builds the syntax tree in `Ast.hs`, keeping source spans for errors. |
| `loadUnit` → `linkUnit` | `Link.hs` loads imports before their users. `Fixity.hs` resolves operators, records and `do`. `Ren.hs` gives each binding a unique name. |
| `inferUnit` → `specializeUses` | `Type.hs` checks mutually recursive bindings together. `Specialize.hs` replaces overloaded operations with concrete implementations or dictionary arguments. |
| `finishProgram` → `desugarModule` | `Core.hs` turns equations and patterns into a smaller expression language. `closureConvertWith` makes each function's captured variables explicit. |
| `emitModule` → `writeProgram` | `Emit.hs` keeps closures reachable from `main` and checks their C entries before the driver opens the output. `Main.hs` writes the runtime and entries in fragments. `rt/uhs.h` defines the entry layout. `rt/rt.c` evaluates lazy values and runs IO. |

For a first read, follow `--no-opt`. In optimized mode `EGraph.hs` compares
equivalent expressions within one lexical scope. For example, it can pass
fields straight from a small producer to a `case` branch, keeping strict
fields in order and lazy fields shared. `Demand.hs` tracks the first
argument a call must evaluate. `Static.hs` proposes specialized calls for
known functions and concrete instances. `Worker.hs` checks when integer
functions can pass unboxed values directly to each other. Some loops can
also check the identity of a runtime-selected callback and use its scalar
entry. `Kernel.hs` handles explicit strict loops, and `Fusion.hs` checks
when a producer and consumer can share a loop. For example, a strict fold
over `filter` can skip rejected elements without building a second list.
The same rules apply to `Data.List.foldl'` when the compiler can prove
that the initial accumulator will be evaluated in the right order.
When the step needs both `Int` arguments in a known order, the runtime can
keep the accumulator unboxed from the first accepted element onward.
For a directly consumed recursive list, the optimizer can also move the
fold into the producer's loop and avoid allocating the input list itself.
For example, `sum (map score (B.unpack bytes))` with an `Int` result can
read the bytes of a `ByteString` slice directly. The same optimization
reads Unicode characters from `Text`. It also applies to filtered counts
and strict left folds, keeping mapped values lazy if the step can ignore them.

Three rules explain much of the code:

* A `Pass s a` runs on state `s` and returns either an error or a value and
  updated state. A failed parser alternative can retry from the original input.
* Inference may discover a helper needs a dictionary after checking its body.
  `Link.inferPass` repeats with those extra arguments and the same fresh-name
  supply, so callers and definitions agree.
* Allocating can move every heap object. Generated C keeps live values in
  `UHS_FRAME` slots. `UHS_PACK` reads those slots after allocating a node.
  A pattern match can cache the constructor tag across guards, but must
  reload the node from its slot before reading fields.

## Change the compiler

Edit `src/`, `lib/base/` or `rt/`. Register new library modules in the
manifest in `build.c`. `./build sources` embeds runtime and library data in
`bin/generated/Uhs/Runtime.hs`; `regen` and `verify` do that automatically.

```sh
./build regen
./build verify
./build
```

`regen` starts by compiling the previous C seed, then uses it to compile
`src/Main.hs` and its imports. Each new generation compiles the same source.
Publication requires consecutive matching C outputs (CRLF normalized), a
standalone smoke test, optimized and reference execution tests with a tiny
heap, and a diagnostic check. `verify` checks the existing seed without
publishing. The last `./build` installs the verified version as `./uhs`.
`./build check` runs the same regression checks on your installed compiler.

See [LOG.md](LOG.md) for the regression suites, supported subset, and commands
to build and run the upstream Koka 3.2.2 compiler.
