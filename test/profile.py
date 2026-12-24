"""Time C emission and measure peak resident memory of the compiler itself."""
import argparse
import os
import re
from pathlib import Path
from time import perf_counter
import subprocess as sp


def measure(command):
    start = perf_counter()
    if os.name == 'nt':
        import ctypes as c
        # PROCESS_MEMORY_COUNTERS starts with two DWORDs and eight SIZE_Ts.
        class Memory(c.Structure):
            _fields_ = [('cb',c.c_uint32), ('faults',c.c_uint32), ('fields',c.c_size_t*8)]
        mem = Memory()
        mem.cb = c.sizeof(mem)
        with sp.Popen(command) as p:
            peak = 0
            while p.poll() is None:
                if c.windll.psapi.GetProcessMemoryInfo(c.c_void_p(int(p._handle)), c.byref(mem), mem.cb):
                    peak = max(peak, mem.fields[0])
                try:
                    p.wait(timeout=.02)
                except sp.TimeoutExpired:
                    pass
            if p.returncode:
                raise sp.CalledProcessError(p.returncode,command)
    else:
        import sys
        with sp.Popen(command) as p:
            _, status, usage = os.wait4(p.pid,0)
            p.returncode = os.waitstatus_to_exitcode(status)
            if p.returncode:
                raise sp.CalledProcessError(p.returncode,command)
            peak = usage.ru_maxrss * (1 if sys.platform == 'darwin' else 1024)
    return perf_counter()-start, peak/1048576


if __name__ == '__main__':
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('compiler',type=Path)
    parser.add_argument('sources',nargs='+',type=Path)
    parser.add_argument('--out',type=Path,default=Path('test/bin/profile'),
                        help='keep emitted modules in a separate directory for revision comparisons')
    args = parser.parse_args()
    os.environ.pop('UHS_HOME',None)
    exe = args.compiler.resolve(strict=True)
    print('compiler bytes:',exe.stat().st_size,'seed bytes:',Path('bootstrap/uhs.c').stat().st_size)
    print('src Haskell lines:',sum(len(p.read_bytes().splitlines()) for p in Path('src').rglob('*.hs')))
    out = args.out
    out.mkdir(parents=True,exist_ok=True)
    for source in args.sources:
        dest = out / (source.stem+'.c')
        elapsed,peak = measure([exe,'--emit-module','-ibin/generated',source,'-o',dest])
        # Static root capacity per generated entry, not dynamic stack usage.
        slots = [int(n) for n in re.findall(rb'^  UHS_FRAME\((\d+),',dest.read_bytes(),re.M)]
        print(f'{source}: {elapsed:.3f}s, {peak:.1f} MiB peak, {dest.stat().st_size} C bytes, '
              f'{len(slots)} entries, {sum(slots)} frame slots, max {max(slots,default=0)}',flush=True)
