#!/usr/bin/env python3
"""Compare UHS acceptance and program behaviour with an independent GHC build."""
import argparse
import os
from pathlib import Path
import random
import re
import subprocess as sp
import tempfile

from check import CC, LIBS, SUFFIX

OUT = Path('test/bin/parity')
TEST = Path('test')
DEFAULT_SEED = 0x554853
BOUNDARIES = [-(2**63), -(2**61)-1, -(2**61), -1, 0, 1, 2**61-1, 2**61, 2**63-1]


def expression(rng, depth):
    if not depth:
        return rng.choice(['x', 'y', f'({rng.choice(BOUNDARIES)})', f'({rng.randint(-41,41)})'])
    a = expression(rng, depth-1)
    op = rng.choice(['+', '-', '*', '*', 'quot', 'rem', 'div', 'mod', 'let', 'if', 'const'])
    if op in ('quot','rem','div','mod'):
        # Exclude division by zero and minBound/-1 (GHC raises overflow).
        d = rng.choice([-97, -7, -2, 2, 3, 11, 121])
        return f'({a} `{op}` ({d}))'
    if op == 'let':
        return f'(let v = {a} in (v + y) * v)'
    if op == 'const':
        return f'(const {a} (error "discarded operand" :: Int))'
    b = expression(rng, depth-1)
    if op == 'if':
        return f'(if {a} < x then {b} else y)'
    return f'({a} {op} {b})'


def generated(seed, size):
    rng = random.Random(seed)
    # Runtime-dependent arguments prevent either compiler from replacing
    # the entire batch by constants. Keep one observation per expression.
    name = f'Generated{seed}'
    lines = [f'module {name} where', 'observe :: Int -> Int -> IO ()', 'observe x y = do']
    for i in range(size):
        expr = expression(rng, rng.randint(2,4))
        if i % 4 == 0:
            expr = f'(foldr (+) y (map (\\x -> {expr}) [(-4)..x]))'
        elif i % 4 == 1:
            expr = f'(let f n acc = if n <= 0 then acc else f (n-1) (acc + {expr}) in f 9 x)'
        lines.append(f'  print ({expr} :: Int)')
    lines += ['main = do', '  c <- getChar', '  let x = fromEnum c - 65',
              '  observe x (9223372036854775807 + x)']
    path = OUT / (name+'.hs')
    path.write_text('\n'.join(lines)+'\n',encoding='utf8')
    return path


def suite(args):
    # These sources are shared as-is: no compiler-specific rewriting of
    # extensions, types or expected output. Avoid untyped Integer benchmarks.
    for name in ('Hello Input Patterns Records ModuleGraph Classes Channels References '
                 'HandleIO IOErrors PackedText Builder IntLoop IntTree MapSum Overflow').split():
        yield TEST/'e2e'/(name+'.hs'), 'run'
    for path in sorted((TEST/'differential/cases').glob('*.hs')):
        yield path,'run'
    for path in sorted((TEST/'parity').glob('*.hs')):
        yield path,'run'
    for path in sorted((TEST/'parity/reject').glob('*.hs')):
        yield path,'reject'
    for path in sorted((TEST/'errors').glob('*.hs')):
        if path.stem not in ('IntegerTooBig','NoMain'):
            yield path,'reject'
    for name in ('StrictZero','StrictSubtract','StrictBoolean','StrictEqual','StrictPattern',
                 'StrictBinding','StrictData','WorkerDemand','UnhandledIO'):
        yield TEST/'runtime-errors'/(name+'.hs'),'throw'
    for i in range(args.batches):
        yield generated(args.seed+i,args.size),'run'


def command(argv, cwd=None, data=b''):
    try:
        return sp.run(argv, input=data, capture_output=True, timeout=180, cwd=cwd)
    except (OSError, sp.TimeoutExpired) as error:
        raise RuntimeError(f'{argv}: {error}') from error


def require(result):
    if result.returncode:
        raise RuntimeError(f'{result.args} exited {result.returncode}: ' +
                           result.stderr.decode(errors='replace')[:2200])


def rejected(result, code):
    # A toolchain failure or a crash must never count as a correct rejection.
    if result.returncode != 1 or code not in result.stderr:
        raise RuntimeError(f'expected diagnostic, got {result.returncode}: {result.stderr[:600]!r}')


def observe(exe, data, kind, marker):
    with tempfile.TemporaryDirectory(dir=OUT) as work:
        p = command([exe.resolve()], work, data)
        if kind == 'throw':
            if p.returncode != 1 or marker not in p.stderr:
                raise RuntimeError(f'expected exception {marker!r}, got {p.returncode}: {p.stderr[:300]!r}')
        else:
            require(p)
            if p.stderr:
                raise RuntimeError(f'unexpected stderr: {p.stderr[:300]!r}')
        files = {str(f.relative_to(work)):f.read_bytes() for f in Path(work).rglob('*') if f.is_file()}
        return p.stdout, files


def inputs(src):
    if src.parent == OUT:
        return [b'!',b'A',b'X',b'z']
    if src.stem == 'Input':
        return [b'world\nZ', b'\n?']
    fixture = src.with_suffix('.input')
    return [fixture.read_bytes() if fixture.exists() else b'']


def check(args, src, kind, variants, roots=(), extensions=()):
    dest = OUT / src.stem
    dest.mkdir(exist_ok=True)
    entry = re.search(r'^module\s+([\w.]+)',src.read_text(encoding='utf8'),re.M)
    ghc = dest / ('ghc'+SUFFIX)
    opts = ['-fno-code'] if kind == 'reject' else ['-O2','-main-is',entry[1] if entry else 'Main','-o',ghc]
    paths = [*extensions,*['-i'+str(root) for root in roots]]
    oracle = command([args.ghc,'-v0','-fforce-recomp','-i','-i'+str(src.parent),*paths,'-outputdir',dest,*opts,src])
    if kind == 'reject':
        if src.name.encode() not in oracle.stderr:
            raise RuntimeError(f'GHC did not diagnose {src}: {oracle.stderr[:600]!r}')
        rejected(oracle,b'Module graph contains a cycle' if src.stem == 'ModuleCycle' else b'error')
    else:
        require(oracle)
    marker = (src.with_suffix('.expected').read_bytes().strip().split(b': ')[-1]
              if kind == 'throw' else None)
    refs = {} if kind == 'reject' else {data:observe(ghc,data,kind,marker) for data in inputs(src)}
    errors = []
    for mode, flags in [('optimized',[]), ('no-opt',['--no-opt'])]:
        c = dest / (mode+'.c')
        result = command([args.compiler,*flags,*paths,'--emit-module',src,'-o',c])
        try:
            if kind == 'reject':
                rejected(result,b'error[E')
                continue
            require(result)
        except RuntimeError as error:
            errors.append(f'{mode}: {error}')
            continue
        for tag,ccflags,obj in variants:
            exe = dest / (mode+'-'+tag+SUFFIX)
            try:
                require(command([CC,'-std=c99',*ccflags,c,obj,'-o',exe,*LIBS]))
                for data,(expected,files) in refs.items():
                    actual,outputs = observe(exe,data,kind,marker)
                    if actual != expected or outputs != files:
                        (dest/'ghc.out').write_bytes(expected)
                        (dest/(mode+'-'+tag+'.out')).write_bytes(actual)
                        if actual == expected:
                            raise RuntimeError(f'file contents differ: {list(files)}, {list(outputs)}')
                        off = next((i for i,(x,y) in enumerate(zip(expected,actual)) if x != y),min(len(expected),len(actual)))
                        line = expected[:off].count(b'\n')+1
                        raise RuntimeError(f'stdin={data!r} line {line} byte {off}: GHC {expected[off:off+70]!r}, UHS {actual[off:off+70]!r}')
            except RuntimeError as error:
                errors.append(f'{mode}/{tag}: {error}')
    if errors:
        raise RuntimeError('\n'.join(errors))


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('compiler',type=Path)
    parser.add_argument('cases',nargs='*')
    parser.add_argument('--ghc',default=os.getenv('GHC','ghc'))
    parser.add_argument('--seed',type=int,default=DEFAULT_SEED)
    parser.add_argument('--size',type=int,default=24)
    parser.add_argument('--batches',type=int,default=3)
    parser.add_argument('--matrix',action='store_true',help='also test C -O0 and default heap')
    args = parser.parse_args()
    if args.seed < 0 or args.size < 1 or args.batches < 0:
        parser.error('expected non-negative seed and batch count, positive size')
    args.compiler = args.compiler.resolve(strict=True)
    os.environ.pop('UHS_HOME',None)
    OUT.mkdir(parents=True,exist_ok=True)
    version = command([args.ghc,'--numeric-version'])
    require(version)
    print(f'GHC {version.stdout.decode().strip()}, seed={args.seed}, {args.size} expressions/batch',flush=True)
    cases = {src.stem:(src,kind) for src,kind in suite(args)}
    unknown = set(args.cases)-set(cases)
    if unknown or not cases:
        parser.error(f'unknown test(s): {sorted(unknown)}')
    variants = []
    configs = [('gc',['-O2','-DUHS_HEAP_WORDS=128','-DUHS_DEBUG_GC'])]
    if args.matrix:
        configs += [('debug',['-O0']),('release',['-O2'])]
    for tag,flags in configs:
        obj = OUT / (tag+'.o')
        require(command([CC,'-std=c99',*flags,'-DUHS_NO_INVOKE_FALLBACK','-c','rt/rt.c','-o',obj]))
        variants.append((tag,flags,obj))
    failures = []
    selected = args.cases or list(cases)
    for name in selected:
        try:
            check(args,*cases[name],variants)
        except RuntimeError as error:
            print(name,error,flush=True)
            failures.append(name)
    if failures:
        raise SystemExit(f'{len(failures)} failed of {len(selected)}: {failures}; artifacts: {OUT}')
    print(f'{len(selected)} parity cases passed in both UHS modes ({len(variants)} C configurations)')


if __name__ == '__main__':
    main()
