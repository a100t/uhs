"""Compare two UHS revisions and GHC on independently generated programs.

Each program gets a runtime input. Time uninstrumented binaries; collect heap
traffic in a separate run. Use the same C compiler, flags and runtime object
for both UHS revisions when the ABI permits it. Report every case.
"""
import argparse
from pathlib import Path
import os
import random
import re
import statistics
import subprocess as sp
from time import perf_counter


def cases(r):
    # Vary closures, argument order, operator mix and branch outcomes. The
    # modules deliberately contain no dependencies on the UHS libraries.
    for k in range(3):
        a,b,c = r.sample(range(3, 97, 2), 3)
        left,right = r.sample(['x+y','x-y','y-x','x*y'], 2)
        yield f'callbacks{k}', f'''
choose flag = if flag then (\\x y z -> ({left}) + z) else (\\x y z -> ({right}) - z)
run f g n a b = if n <= 0 then a+b else
  let t = f a b n
      u = g b n a
  in t `seq` u `seq` run g f (n-1) t u
work n = run (choose (n > {a})) (choose (n <= {b})) (n*2200) {c} 5
'''
        yield f'states{k}', f'''
data Step = Go !Int !Int | Skip !Int | Done Int
tick n x = if n <= 0 then Done x else if x `mod` 7 < {k+2}
           then Skip (x+{a}) else Go (n-1) (x*{b}-n)
run n x = case tick n x of
  Done y -> y
  Skip y -> run (n-2) (y*{c})
  Go i y -> run i (y+{a})
work n = run (n*3500) n
'''
        yield f'closures{k}', f'''
work n = let go i x y = if i <= 0 then x+y else
               let a = (x+{a})*(y-{b})
                   b = if x < y then y+{c} else i-x
               in a `seq` b `seq` go (i-1) b a
         in go (n*2400) n 1
'''
        yield f'lists{k}', f'''
build n | n <= 0 = []
        | otherwise = (n `mod` {a}):build (n-1)
reduce f xs a = case xs of
  [] -> a
  y:ys -> let b = f a y in b `seq` reduce f ys b
work n = reduce (\\u v -> u*{b} + v) (filter (>{k}) (build (n*1200))) {c}
'''
    # Draw these after the original cases to keep old seeds reproducible.
    for k in range(3):
        a,b,c = r.sample(range(7, 101, 2), 3)
        yield f'helpers{k}', f'''
score :: Int -> Int -> Int
score x y = if x < y then x*{a}-y else x+y*{b}
offset :: Int -> Int
offset x = let r = x `mod` {c} in if r < {a} then r-x else r+2*x
walk :: Int -> Int -> Int
walk n x = if n <= 0 then x else
  let a = score x n
      b = offset a + score n a
  in a `seq` b `seq` walk (n-1) b
work x = walk (x*2000) x
'''
        yield f'functions{k}', f'''
change :: Int -> Int
change x = if x < 0 then {c}-x else x*{a}-{b}
repeatWith :: (Int -> Int) -> Int -> Int -> Int
repeatWith f 0 x = x
repeatWith f n x = let v = f x in v `seq` repeatWith f (n-1) v
work x = repeatWith change (x*2400) (x+{b})
'''
        yield f'instances{k}', f'''
update :: (Ord a,Num a) => Int -> a -> a -> a
update n a b = if n <= 0 then a else
  let next = if a < b then b-a else a*{a}+b
  in next `seq` update (n-1) b next
work x = update (x*180) {b} {c}
'''


def timed(command, data=b''):
    start = perf_counter()
    p = sp.run(command, input=data, capture_output=True, timeout=300)
    if p.returncode:
        raise SystemExit(f'{command}: {p.returncode} {p.stderr.decode(errors="replace")}')
    return 1000*(perf_counter()-start), p.stdout.replace(b'\r\n',b'\n'), p.stderr


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('before',type=Path)
    parser.add_argument('after',type=Path)
    parser.add_argument('--seed',type=int,default=20471)
    parser.add_argument('--samples',type=int,default=5)
    parser.add_argument('--ghc',default=os.getenv('GHC','ghc'))
    args = parser.parse_args()
    if args.samples < 1:
        parser.error('samples must be positive')
    out = Path('test/bin/throughput') / str(args.seed)
    out.mkdir(parents=True,exist_ok=True)
    os.environ.pop('UHS_HOME',None)
    win = os.name == 'nt'
    cc = [os.getenv('CC','gcc' if win else 'cc'),'-std=c99','-O2']
    for name,flags in [('rt',[]),('stats',['-DUHS_STATS'])]:
        timed([*cc,*flags,'-DUHS_NO_INVOKE_FALLBACK','-c','rt/rt.c','-o',out/(name+'.o')])
    print('seed', args.seed, 'GHC',timed([args.ghc,'--numeric-version'])[1].decode().strip())
    print('case  old_ms new_ms ghc_ms   old_cells new_cells   old_bytes new_bytes ghc_bytes')
    for name,program in cases(random.Random(args.seed)):
        src = out / (name+'.hs')
        src.write_text('module Main where\nwork :: Int -> Int\n'+program+'\nmain = getChar >>= print . work . fromEnum\n',encoding='ascii')
        programs = [out/(name+'-'+s+('.exe' if win else '')) for s in ['old','new','ghc','probe']]
        timed([args.ghc,'-v0','-fforce-recomp','-O2','-optl-s','-outputdir',out,src,'-o',programs[2]])
        refs = {data:timed([programs[2]],data)[1] for data in [b'!',b'A',b'z']}
        counts = []
        for i,compiler in enumerate([args.before,args.after]):
            c = out/(name+str(i)+'.c')
            timed([compiler.resolve(strict=True),'--emit-module',src,'-o',c])
            for obj,exe in [('rt',programs[i]),('stats',programs[3])]:
                timed([*cc,'-s',c,out/(obj+'.o'),'-o',exe,*([] if win else ['-lm'])])
                for data,ref in refs.items():
                    _,actual,err = timed([exe],data)
                    if ref != actual:
                        raise SystemExit(f'{name} {exe} input={data!r}: {actual!r} != {ref!r}')
                if obj == 'stats':
                    counts.append(int(re.search(rb'UHS cells=(\d+)',err)[1]))
        times = [[],[],[]]
        for sample in range(args.samples):
            for j in range(3):
                i = (sample+j)%3
                ms,actual,_ = timed([programs[i]],b'z')
                if actual != refs[b'z']:
                    raise SystemExit(f'unstable output from {programs[i]}')
                times[i].append(ms)
        print(name,*(round(statistics.median(t),2) for t in times),*counts,
              *(exe.stat().st_size for exe in programs[:3]),flush=True)


if __name__ == '__main__':
    main()
