#!/usr/bin/env python3
"""Portable execution and differential tests for an already built UHS compiler."""
import argparse
import difflib
import os
from pathlib import Path
import random
import statistics
import subprocess as sp
import tempfile
import time

from differential import generate

OUT = Path('test/bin/check')
CC = os.environ.get('CC', 'gcc' if os.name == 'nt' else 'cc')
MHS = [os.environ.get('MHS', 'mhs'), '-q']
if os.getenv('MHS_BASE'):
    MHS.append('-p' + os.environ['MHS_BASE'])
SUFFIX = '.exe' if os.name == 'nt' else ''
LIBS = [] if os.name == 'nt' else ['-lm']


def run(*args, data=b'', cwd=None):
    p = sp.run(args, input=data, capture_output=True, timeout=120, cwd=cwd)
    if p.returncode or p.stderr:
        raise RuntimeError(f'{args}: {p.returncode}\n{p.stderr.decode(errors="replace")}')
    return p.stdout.replace(b'\r\n', b'\n')


def compare(expected, actual):
    if expected != actual:
        diff = difflib.unified_diff(expected.decode().splitlines(True),
                                    actual.decode().splitlines(True), 'expected', 'actual')
        raise ValueError(''.join(diff))


def programs():
    for name in ['nbody', 'mandelbrot']:
        src = Path('not-working') / (name + '.hs')
        if src.is_file():
            yield src
    for folder in ['e2e', 'runtime-errors', 'programs', 'differential', 'differential/cases']:
        yield from sorted((Path('test') / folder).glob('*.hs'))
    rng = random.Random(generate.SEED)
    for i in range(1, generate.COUNT + 1):
        path = OUT / f'Structural{i:03d}.hs'
        path.write_text(generate.module_source(i, rng), encoding='utf-8')
        yield path


def check(src, compiler, flags, extra, objects):
    c = OUT / (src.stem + '.c')
    exe = OUT / (src.stem + SUFFIX)
    run(compiler, *extra, src.as_posix(), '-o', c)
    native = [src.with_suffix('.c')] if src.stem == 'ForeignCalls' else []
    sp.run([CC, '-std=c99', *flags, c, *objects, *native, '-o', exe, *LIBS], check=True, timeout=120)
    if src.parent.name == 'not-working':
        if src.stem == 'nbody':
            for steps, end in [('0',b'-0.169075164'),('1000',b'-0.169087605')]:
                compare(b'-0.169075164\n'+end+b'\n',run(exe,steps))
        else:
            for width in [16,64]:
                p = sp.run([exe,str(width)],capture_output=True,check=True,timeout=120)
                if p.stderr:
                    raise RuntimeError(p.stderr)
                check_bitmap(p.stdout,width)
        return
    if src.parent.name == 'runtime-errors':
        # Rewrites such as x*0 -> 0 are unsound if x is bottom. Require the
        # original exception, rather than accepting any crash as success.
        failure_output(src, [exe])
        return
    inputs = list(src.parent.glob(src.stem + '*.in')) or [src.with_suffix('.input')]
    for fixture in inputs:
        data = fixture.read_bytes() if fixture.exists() else b''
        if src.stem == 'Input':
            data = b'world\nZ'
        if src.stem == 'HandleIO':
            with tempfile.TemporaryDirectory(dir=OUT) as scratch:
                output = run(exe.resolve(), cwd=scratch)
                if (Path(scratch) / 'bytes').read_bytes() != bytes([0,13,10,255]):
                    raise ValueError('binary IO altered stored bytes')
        else:
            output = run(exe, data=data)
        golden = fixture.with_suffix('.expected')
        if golden.exists():
            compare(golden.read_bytes().replace(b'\r\n', b'\n'), output)
        if src.parent.name != 'e2e':
            compare(run(*MHS, '-r', src.as_posix(), data=data), output)


def check_bitmap(output, width):
    # Never normalize newlines in the binary raster. The supplied program
    # starts bx at 1, so it writes one fewer byte than the row contains.
    magic, dimensions, raster = output.split(b'\n',2)
    compare(b'P4',magic.rstrip(b'\r'))
    compare(f'{width} {width}'.encode(),dimensions.rstrip(b'\r'))
    stride = width // 8
    if len(raster) != width * stride:
        raise ValueError(f'bad PBM length {len(raster)}')
    step = 2.0 / width
    for y in range(width):
        ci = y * step - 1.0
        for byte in range(stride - 1):
            expected = 0
            for x in range(byte*8,byte*8+8):
                cr = x * step - 1.5
                r = i = 0.0
                for _ in range(50):
                    if r*r + i*i > 4.0:
                        break
                    r,i = r*r-i*i+cr,(r+r)*i+ci
                expected = expected*2 + int(r*r+i*i <= 4.0)
            if raster[y*stride+byte] != expected:
                raise ValueError(f'wrong PBM pixel group at row {y}, byte {byte}')


def failure_output(src, command):
    p = sp.run(command, input=b'', capture_output=True, timeout=120)
    if p.returncode != 1 or p.stdout:
        raise RuntimeError(f'expected error, got {p.returncode}: {p.stdout!r} {p.stderr!r}')
    compare(src.with_suffix('.expected').read_bytes().replace(b'\r\n', b'\n'),
            p.stderr.replace(b'\r\n', b'\n'))


def benchmark(compiler, extra, objects, cases):
    suite = [Path(p) for p in ['test/e2e/Stress.hs', 'test/differential/Interpreter.hs',
                              'test/differential/MorePrelude.hs', 'test/e2e/IntLoop.hs',
                              'test/e2e/IntTree.hs', 'test/e2e/MapSum.hs']]
    unknown = set(cases) - {src.stem for src in suite}
    if unknown:
        raise SystemExit(f'unknown benchmark(s): {sorted(unknown)}')
    for src in suite:
        if cases and src.stem not in cases:
            continue
        c = OUT / 'bench.c'
        exe = OUT / ('bench' + SUFFIX)
        def elapsed(n, *args):
            samples = []
            for _ in range(n):
                start = time.perf_counter()
                run(*args)
                samples.append(time.perf_counter() - start)
            return statistics.median(samples) * 1000
        emit = elapsed(3, compiler, *extra, src, '-o', c)
        build = elapsed(3, CC, '-std=c99', '-O2', c, *objects, '-o', exe, *LIBS)
        golden = src.with_suffix('.expected')
        if golden.exists():
            compare(golden.read_bytes().replace(b'\r\n', b'\n'), run(exe))
        runtime = elapsed(7, exe)
        print(f'{src.stem}: emit {emit:.1f} ms, {c.stat().st_size} bytes, '
              f'cc {build:.1f} ms, run {runtime:.1f} ms', flush=True)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('compiler', type=Path)
    parser.add_argument('cases', nargs='*')
    parser.add_argument('--bench', action='store_true')
    parser.add_argument('--stress-gc', action='store_true')
    parser.add_argument('--no-opt', action='store_true')
    parser.add_argument('--errors', action='store_true', help='check diagnostic goldens only')
    parser.add_argument('--split-runtime', action='store_true', help='compile the runtime once and link each module against it')
    parser.add_argument('--base', help='MicroHs base.pkg path')
    args = parser.parse_args()
    global OUT
    if args.no_opt:
        OUT = OUT / 'no-opt'
    if args.base:
        MHS.append('-p' + args.base)
    OUT.mkdir(parents=True, exist_ok=True)
    os.environ.pop('UHS_HOME', None)
    compiler = args.compiler.resolve(strict=True)
    flags = ['-O2']
    if args.stress_gc:
        flags += ['-DUHS_DEBUG_GC', '-DUHS_HEAP_WORDS=128']
    extra = ['--no-opt'] if args.no_opt else []
    objects = []
    if args.split_runtime:
        obj = OUT / 'runtime.o'
        run(CC, '-std=c99', *flags, '-DUHS_NO_INVOKE_FALLBACK', '-c', 'rt/rt.c', '-o', obj)
        extra.append('--emit-module')
        objects.append(obj)
    else:
        extra.append('--emit-c')
    if args.bench:
        benchmark(compiler, extra, objects, args.cases)
        return
    failures = []
    count = 0
    sources = sorted(Path('test/errors').glob('*.hs')) if args.errors else programs()
    for src in sources:
        if args.no_opt and src.stem == 'Fusion':
            # The unoptimized program would traverse the entire Int domain.
            continue
        if args.cases and src.stem not in args.cases:
            continue
        count += 1
        try:
            if args.errors:
                dest = OUT / 'unexpected.c'
                previous = b'/* last successful build */\n'
                dest.write_bytes(previous)
                failure_output(src, [compiler, '--emit-c', src.as_posix(), '-o', dest])
                compare(previous, dest.read_bytes())
            else:
                check(src, compiler, flags, extra, objects)
        except (sp.SubprocessError, RuntimeError, ValueError) as error:
            print(src.stem, error, flush=True)
            failures.append(src.stem)
    if not count or failures:
        raise SystemExit(f'{len(failures)} failed of {count}: {failures}')
    print(f'{count} {"diagnostics" if args.errors else "programs"} passed')


if __name__ == '__main__':
    main()
