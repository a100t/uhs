"""Compare complete output against GHC before reporting timings or allocations."""
from argparse import ArgumentParser
from pathlib import Path
from statistics import median
from time import perf_counter
import os
import subprocess as sp


def run(*args, data=b''):
    start = perf_counter()
    result = sp.run(args, input=data, stdout=sp.PIPE, check=True, timeout=900)
    return perf_counter() - start, result.stdout.replace(b'\r\n', b'\n')


def main():
    parser = ArgumentParser(description=__doc__)
    parser.add_argument('compiler', type=Path)
    parser.add_argument('--ghc', default=os.getenv('GHC', 'ghc'))
    parser.add_argument('--samples', type=int, default=3)
    parser.add_argument('--runtime', type=Path, help='prebuilt runtime for repeated compilations')
    parser.add_argument('--cases', nargs='+', help='source stems to run (default: all)')
    parser.add_argument('--allocations', action='store_true', help='run a separate instrumented build')
    args = parser.parse_args()
    if args.samples < 1:
        parser.error('--samples must be positive')
    os.environ.pop('UHS_HOME',None)
    os.environ.pop('UHS_RTS_OBJECT',None)
    if args.runtime:
        os.environ['UHS_RTS_OBJECT'] = str(args.runtime.resolve(strict=True))
    out = Path('test/bin/stress')
    out.mkdir(parents=True, exist_ok=True)
    ext = '.exe' if os.name == 'nt' else ''
    print('GHC', run(args.ghc, '--numeric-version')[1].decode().strip(), flush=True)
    compiler = args.compiler.resolve(strict=True)
    sources = sorted(Path('.').glob('stress_test*.hs')) + sorted(Path('test/workloads').glob('*.hs'))
    if args.cases:
        sources = [p for p in sources if p.stem in args.cases]
        missing = set(args.cases) - {p.stem for p in sources}
        if missing:
            parser.error('unknown cases: ' + ', '.join(sorted(missing)))
    cc = os.environ.get('CC', 'gcc' if os.name == 'nt' else 'cc')
    if args.allocations:
        run(cc, '-std=c99', '-O2', '-DUHS_STATS', '-DUHS_NO_INVOKE_FALLBACK', '-c', 'rt/rt.c', '-o', out/'counts.o')
    for src in sources:
        name = src.stem
        ghc, uhs = [out/(name+'-'+suffix+ext) for suffix in ('ghc','uhs')]
        gt, _ = run(args.ghc, '-O2', '-v0', '-fforce-recomp', '-optl-s', '-outputdir', out, src, '-o', ghc)
        ut, _ = run(compiler, src, '-o', uhs)
        inputs = [b'!', b'T', b'z'] if src.parent.name == 'workloads' else [b'']
        refs = {data:run(ghc,data=data)[1] for data in inputs}
        for data in inputs:
            if run(uhs,data=data)[1] != refs[data]:
                raise SystemExit(f'{name}: output differs for input {data!r}')
        if args.allocations:
            c = out/(name+'-counts.c')
            measured = out/(name+'-counts'+ext)
            run(compiler,'--emit-module',src,'-o',c)
            run(cc,'-std=c99','-O2',c,out/'counts.o','-o',measured,*([] if os.name=='nt' else ['-lm']))
            probe = sp.run([measured], input=inputs[-1], capture_output=True, check=True, timeout=900)
            if probe.stdout.replace(b'\r\n',b'\n') != refs[inputs[-1]]:
                raise SystemExit(f'{name}: instrumented output differs')
            print(name,probe.stderr.decode().strip(),flush=True)
        expected = refs[inputs[-1]]
        print(expected.decode(), end='', flush=True)
        times = {ghc: [], uhs: []}
        for i in range(args.samples):
            for exe in ([uhs,ghc] if i%2 else [ghc,uhs]):
                t, data = run(exe,data=inputs[-1])
                if data != expected:
                    raise SystemExit(f'{exe}: output differs: {data!r}')
                times[exe].append(t)
        for exe,t in [(ghc,gt),(uhs,ut)]:
            print(f'{exe.name}: build {t:.3f}s, median {median(times[exe]):.4f}s, {exe.stat().st_size} bytes',flush=True)


if __name__ == '__main__':
    main()
