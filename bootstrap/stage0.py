#!/usr/bin/env python3
"""Optional independent audit with MicroHs. Compile build.c first."""
import os
from pathlib import Path
import subprocess as sp
import sys

ROOT = Path(__file__).resolve().parents[1]
BIN = ROOT / 'bin'
WINDOWS = os.name == 'nt'
CC = os.environ.get('CC', 'gcc' if WINDOWS else 'cc')
EXE = '.exe' if WINDOWS else ''


def run(*args):
    sp.run(args, check=True, cwd=ROOT)


def stage0():
    BIN.mkdir(exist_ok=True)
    run(ROOT / ('build' + EXE), 'sources')
    target = BIN / ('uhs0' + EXE)
    root = Path(os.environ.get('MHSDIR', '.')).resolve()
    runtime = root / 'src/runtime'
    if WINDOWS and (runtime / 'eval.c').exists():
        # Use the matching pre-built base package. The same RTS objects link
        # both the distribution compiler and its generated stage-0 program.
        objects = ['-I' + str(runtime), '-I' + str(runtime / 'windows')]
        for name in ['main', 'eval']:
            obj = BIN / (name + '.o')
            run(CC, '-O3', '-I' + str(runtime), '-I' + str(runtime / 'windows'),
                '-include', 'bootstrap/mingw.h', '-c', runtime / (name + '.c'), '-o', obj)
            objects.append(obj)
        mhs = BIN / 'mhs.exe'
        run(CC, *objects, root / 'generated/mhs.c', '-o', mhs)
        run(mhs, '-p' + str(root / 'generated/base.pkg'), '-isrc', '-ibin/generated', 'src/Main.hs',
            '-o', 'bin/stage0.c')
        run(CC, *objects, 'bin/stage0.c', '-o', target)
    else:
        mhs = os.getenv('MHS') or (root / 'bin/mhs' if (root / 'bin/mhs').is_file() else 'mhs')
        run(mhs, '-isrc', '-ibin/generated', 'src/Main.hs', '-o', target)
    return target


if __name__ == '__main__':
    if len(sys.argv) > 1:
        os.environ['MHSDIR'] = sys.argv[1]
    print(stage0())
