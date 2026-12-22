"""Build the two user stress programs in isolation and check each run against GHC."""
from argparse import ArgumentParser
from pathlib import Path
from statistics import median
from time import perf_counter
import os
import subprocess as sp


def run(*args):
    start = perf_counter()
    result = sp.run(args, stdout=sp.PIPE, check=True, timeout=900)
    return perf_counter() - start, result.stdout.replace(b'\r\n', b'\n')


def main():
    parser = ArgumentParser(description=__doc__)
    parser.add_argument('compiler', type=Path)
    parser.add_argument('--ghc', default=os.getenv('GHC', 'ghc'))
    parser.add_argument('--samples', type=int, default=3)
    parser.add_argument('--runtime', type=Path, help='prebuilt runtime for repeated compilations')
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
    for name in ['stress_test','stress_test2']:
        src = name+'.hs'
        ghc, uhs = [out/(name+'-'+suffix+ext) for suffix in ('ghc','uhs')]
        gt, _ = run(args.ghc, '-O2', '-v0', '-fforce-recomp', '-optl-s', '-outputdir', out, src, '-o', ghc)
        ut, _ = run(args.compiler.resolve(strict=True), src, '-o', uhs)
        times = {ghc: [], uhs: []}
        for i in range(args.samples):
            for exe in ([uhs,ghc] if i%2 else [ghc,uhs]):
                t, data = run(exe)
                if not i and exe == ghc:
                    expected = data
                    print(data.decode(), end='', flush=True)
                if data != expected:
                    raise SystemExit(f'{exe}: output differs: {data!r}')
                times[exe].append(t)
        for exe,t in [(ghc,gt),(uhs,ut)]:
            print(f'{exe.name}: build {t:.3f}s, median {median(times[exe]):.4f}s, {exe.stat().st_size} bytes',flush=True)


if __name__ == '__main__':
    main()
