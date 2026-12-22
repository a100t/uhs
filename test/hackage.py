#!/usr/bin/env python3
"""Compile known upstream Hackage modules without preprocessing or editing them."""
import argparse
import hashlib
import io
import os
from pathlib import Path
import tarfile
import urllib.request

from parity import CC, OUT, check, command, require

PACKAGES = {
    'composition-1.0.2.1': ('7123300f5eca5a7cec4eb731dc0e9c2c44aabe26b37e6579582a7267d9f7ad6a',
                            'CompositionProbe', ['Data/Composition.hs']),
    'split-0.2.5': ('52da404e8397c1ab238354c8d4fd9a7e9c5cac8849cc2ce2e45facc85e74a913',
                    'SplitProbe', ['Data/List/Split.hs','Data/List/Split/Internals.hs']),
    'primes-0.2.1.0': ('74d66558fb638ea4d31eae2fe1a294cb5a9d64491314305d74a11d93f277c65b',
                       'PrimesProbe', ['Data/Numbers/Primes.hs']),
    'FloatingHex-0.5': ('a3a37a0f373a09a1261954b737959a7129b79e3e8f775b981bbe4abb85016830',
                        'FloatingHexProbe', ['Data/Numbers/FloatingHex.hs']),
}


def sources(package, offline):
    digest, _, modules = PACKAGES[package]
    prefix = '' if package.startswith(('primes-','FloatingHex-')) else 'src/'
    root = OUT / package
    root.mkdir(parents=True, exist_ok=True)
    archive = root / 'source.tar.gz'
    if archive.is_file():
        raw = archive.read_bytes()
    elif not offline:
        url = f'https://hackage-content.haskell.org/package/{package}.tar.gz'
        with urllib.request.urlopen(url,timeout=30) as request:
            raw = request.read(1024*1024)
    else:
        raise SystemExit(f'no cached archive for {package}')
    if hashlib.sha256(raw).hexdigest() != digest:
        raise SystemExit(f'wrong SHA256 for {package}')
    if not archive.exists():
        archive.write_bytes(raw)
    # Extract only pinned regular source files; never execute package setup.
    with tarfile.open(fileobj=io.BytesIO(raw),mode='r:gz') as tar:
        for name in modules:
            member = tar.getmember(package+'/'+prefix+name)
            if not member.isfile():
                raise SystemExit(f'expected regular source file {member.name}')
            dest = root / 'src' / name
            dest.parent.mkdir(parents=True,exist_ok=True)
            dest.write_bytes(tar.extractfile(member).read())
    return root / 'src'


def main():
    p = argparse.ArgumentParser(description=__doc__)
    p.add_argument('compiler',type=Path)
    p.add_argument('packages',nargs='*')
    p.add_argument('--ghc',default=os.getenv('GHC','ghc'))
    p.add_argument('--offline',action='store_true')
    p.add_argument('--fetch-only',action='store_true')
    args = p.parse_args()
    args.compiler = args.compiler.resolve(strict=True)
    os.environ.pop('UHS_HOME',None)
    selected = args.packages or list(PACKAGES)
    if set(selected)-PACKAGES.keys():
        p.error(f'choose from {list(PACKAGES)}')
    roots = {package:sources(package,args.offline) for package in selected}
    if args.fetch_only:
        return
    flags = ['-O2','-DUHS_DEBUG_GC','-DUHS_HEAP_WORDS=128']
    obj = OUT / 'package-runtime.o'
    require(command([CC,'-std=c99',*flags,'-DUHS_NO_INVOKE_FALLBACK','-c','rt/rt.c','-o',obj]))
    for package,root in roots.items():
        source = Path('test/projects') / (PACKAGES[package][1]+'.hs')
        extensions = ['-XNoImplicitPrelude'] if package.startswith('composition-') else []
        check(args,source,'run',[('gc',flags,obj)],[root],extensions)
        print(f'{package}: both UHS modes agreed with GHC',flush=True)


if __name__ == '__main__':
    main()
