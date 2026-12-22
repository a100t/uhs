#!/usr/bin/env python3
"""Measure optimized native executables on identical source and runtime input."""
import argparse
import os
from pathlib import Path
from statistics import median
import subprocess as sp
from time import perf_counter

from check import CC, SUFFIX, LIBS, compare


def timed(*cmd, data=b''):
    start = perf_counter()
    p = sp.run(cmd, input=data, stdout=sp.PIPE, timeout=180, check=True)
    return (perf_counter() - start) * 1000, p.stdout.replace(b'\r\n', b'\n')


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('compiler', type=Path)
    parser.add_argument('--ghc', default=os.environ.get('GHC', 'ghc'))
    parser.add_argument('--samples', type=int, default=7)
    args = parser.parse_args()
    compiler = args.compiler.resolve(strict=True)
    out = Path('test/bin/compare')
    out.mkdir(parents=True, exist_ok=True)
    os.environ.pop('UHS_HOME', None)
    print('GHC', timed(args.ghc, '--numeric-version')[1].decode().strip())
    rt = out / 'rt.o'
    flags = ['-std=c99', '-O2']
    setup, _ = timed(CC, *flags, '-DUHS_NO_INVOKE_FALLBACK', '-c', 'rt/rt.c', '-o', rt)
    print(f'One-time runtime build: {setup:.1f} ms')
    print('case compiler build_ms bytes median_ms')
    cases = sorted(Path('test/bench').glob('*.hs'))
    cases += [Path('test/e2e') / (n + '.hs') for n in ['Records','Patterns','ModuleGraph']]
    for src in cases:
        c = out / (src.stem + '.c')
        uhs, ghc = [out / (src.stem + name + SUFFIX) for name in ['Uhs','Ghc']]
        emit, _ = timed(compiler, '--emit-module', src, '-o', c)
        cc, _ = timed(CC, *flags, '-s', c, rt, '-o', uhs, *LIBS)
        build, _ = timed(args.ghc, '-v0', '-fforce-recomp', '-O2', '-optl-s', '-itest/e2e',
                         '-outputdir', out, '-main-is', src.stem, src, '-o', ghc)
        for data in [b'M', b'P']:
            _, expected = timed(ghc, data=data)
            compare(expected, timed(uhs, data=data)[1])
        times = {uhs: [], ghc: []}
        for sample in range(args.samples):
            for exe in ([ghc,uhs] if sample % 2 else [uhs,ghc]):
                elapsed, output = timed(exe, data=b'P')
                compare(expected, output)
                times[exe].append(elapsed)
        for name, exe, ms in [('UHS',uhs,emit+cc),('GHC',ghc,build)]:
            print(f'{src.stem} {name} {ms:.1f} {exe.stat().st_size} {median(times[exe]):.1f}', flush=True)


if __name__ == '__main__':
    main()
