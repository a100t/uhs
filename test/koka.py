"""Optional upstream integration test. Build UHS with build.c first."""
import argparse
import os
from pathlib import Path
import subprocess as sp
import sys


def main():
    cli = argparse.ArgumentParser(description=__doc__)
    cli.add_argument('koka', type=Path)
    cli.add_argument('isocline', type=Path)
    cli.add_argument('--compiler', type=Path, default=Path('uhs.exe' if os.name == 'nt' else 'uhs'))
    cli.add_argument('--probe', help='component name, e.g. Parse, Core, Options')
    args = cli.parse_args()
    uhs = args.compiler.resolve(strict=True)
    src = args.koka.resolve(strict=True) / 'src'
    platform = src / 'Platform/cpp'
    iso = args.isocline.resolve(strict=True)
    alex = Path('test/bin/alex')
    sp.run([sys.executable, 'bootstrap/alex.py', src/'Syntax/Lexer.x', '-o', alex/'Syntax/Lexer.hs'], check=True)
    win = os.name == 'nt'
    name = 'uhs-koka-' + (args.probe.lower() if args.probe else 'plain')
    exe = Path(name + ('.exe' if win else '')).resolve()
    entry = Path('test/projects',args.probe+'Probe.hs') if args.probe else src/'Main/plain/Main.hs'
    flags = ['-XAutoCPP', *(['-DWINDOWS'] if win else []), '-D__GLASGOW_HASKELL__=706', '-DREADLINE=0',
             '-ilib/isocline', '-itest/bin/parity/FloatingHex-0.5/src', '-i', alex, '-i', src, '-i', platform,
             '-I'+str(platform/'Platform'), '-imacros', 'bootstrap/koka-plain.h']
    sp.run([uhs,'--emit-c',*flags,entry,'-o',name+'.c'],check=True)
    sp.run([os.getenv('CC','gcc' if win else 'cc'),'-std=c99','-Os','-s',
            *(['-Wl,--stack,1073741824'] if win else []),'-I'+str(iso/'include'),name+'.c',
            'lib/isocline/bridge.c',iso/'src/isocline.c',platform/'Platform/cconsole.c',
            '-o',exe,*([] if win else ['-lm'])],check=True)
    sp.run([exe] if args.probe else [exe,'--version'],check=True)


if __name__ == '__main__':
    main()
