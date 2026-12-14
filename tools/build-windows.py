"""Build a Windows x64 JMO using jamovi's R and an isolated library."""
import argparse
import hashlib
import os
from pathlib import Path
import re
import shutil
import subprocess
import tempfile
import zipfile

SOURCE = Path(__file__).resolve().parents[1]


def sha256(path):
    return hashlib.sha256(path.read_bytes()).hexdigest()


def build(args, work):
    app = args.jamovi.resolve()
    rhome = app / 'Frameworks/R'
    bin_dir = rhome / 'bin/x64'
    tools = args.rtools.resolve()
    gcc = tools / 'x86_64-w64-mingw32.static.posix/bin'
    if (app / 'Resources/version').read_text().strip() != '2.7.41.0':
        raise SystemExit('This build targets jamovi 2.7.41.0 for Windows x64.')
    for path, checksum in [
        (args.mfrmr, '2dc3b49d7c0ad117e0a933e6d0e2a27253059378d344bd89011a5bcb71d88e04'),
        (args.lpSolve, '46c39607d3f256e40174c9c81fb476280291c1bcd894d99f9789a3a3d52ca2d7'),
    ]:
        if sha256(path) != checksum:
            raise SystemExit(f'Unexpected source archive {path}')
        shutil.copyfile(path, work / path.name)

    stage = work / 'jamoviMfrmr'
    lib = stage / 'build/R4.5.0-x64-win64'
    lib.mkdir(parents=True)
    for name in ('DESCRIPTION', 'LICENSE', 'NAMESPACE'):
        shutil.copyfile(SOURCE / name, stage / name)
    for name in ('R', 'inst', 'jamovi', 'data'):
        shutil.copytree(SOURCE / name, stage / name)
    shutil.copyfile(SOURCE / 'LICENSE.md', stage / 'inst' / 'LICENSE.md')

    # The Windows application omits R's include directory. Supply just
    # the development headers, keeping jamovi's own R.dll and R packages.
    headers = work / 'headers'
    shutil.copytree(args.include, headers / 'include')
    shutil.copytree(args.cpp11, headers / 'cpp11')
    env = os.environ.copy()
    for key in ('R_LIBS', 'LANG', 'LC_ALL', 'LC_CTYPE'):
        env.pop(key, None)
    env.update(R_HOME=str(rhome), R_LIBS_USER=str(headers),
               R_LIBS_SITE=str(app / 'Resources/modules/base/R'),
               R_XTRA_CPPFLAGS=f'-I"{headers.as_posix()}/include" -DNDEBUG',
               LANGUAGE='en', MAKEFLAGS='-j3',
               PATH=os.pathsep.join(map(str, (bin_dir, gcc, tools / 'usr/bin', env['PATH']))))
    # With GCC 14.3 and cpp11 0.5.5, -O2 exhausts the 2 MiB stack of
    # jamovi-engine during design parsing. Rscript alone misses this failure.
    makevars = work / 'Makevars.win'
    makevars.write_text('CXXFLAGS = -Os -Wall -mfpmath=sse -msse2 -mstackrealign -fstack-usage\n'
                        'CXX17FLAGS = $(CXXFLAGS)\n', encoding='ascii')
    env['R_MAKEVARS_USER'] = str(makevars)

    def run(*cmd):
        subprocess.run(cmd, cwd=work, env=env, check=True)

    run(bin_dir / 'Rscript.exe', '--vanilla', '-e',
        'stopifnot(getRversion() == "4.5.0", R.version$arch == "x86_64", '
        'packageVersion("cpp11") == "0.5.5")')
    run(bin_dir / 'R.exe', '--vanilla', 'CMD', 'INSTALL', '--no-help', '--no-docs',
        '--no-html', '--no-multiarch', '-l', lib, args.lpSolve.name, args.mfrmr.name)
    candidate = work / 'module.jmo'
    run('node.exe', args.jmc.resolve(), '--build', stage, '--home', app,
        '--assume-app-version', '2.7.41', '--skip-deps', '--jmo', candidate)
    check = work / 'check'
    with zipfile.ZipFile(candidate) as z:
        z.extractall(check)
    module = check / 'jamoviMfrmr'
    if 'rVersion: 4.5.0-x64' not in (module / 'jamovi.yaml').read_text(encoding='utf-8'):
        raise SystemExit('Wrong R version or platform in module manifest.')
    for name in ('lpSolve', 'mfrmr'):
        dll = module / 'R' / name / 'libs/x64' / (name + '.dll')
        dump = subprocess.check_output([gcc / 'objdump.exe', '-p', dll], env=env)
        imports = re.findall(rb'dll name: (\S+)', dump.lower())
        if (b'pei-x86-64' not in dump or b'r.dll' not in imports or
                any(x not in (b'kernel32.dll', b'r.dll') and
                    not x.startswith(b'api-ms-win-crt-') for x in imports)):
            raise SystemExit(f'Unexpected DLL architecture or imports {name} {imports}')
    env['R_LIBS_USER'] = str(module / 'R')
    env['PATH'] = os.pathsep.join((str(bin_dir), os.environ['SystemRoot'] + r'\System32',
                                   os.environ['SystemRoot']))
    run(bin_dir / 'Rscript.exe', '--vanilla', SOURCE / 'tests/regression.R')
    with candidate.open('rb') as src, args.output.open('xb') as dest:
        shutil.copyfileobj(src, dest)
    print(sha256(args.output), args.output)


if __name__ == '__main__':
    p = argparse.ArgumentParser(description=__doc__)
    for name in ('mfrmr', 'lpSolve', 'output'):
        p.add_argument(name, type=Path)
    for name in ('jamovi', 'jmc', 'include', 'cpp11'):
        p.add_argument('--' + name, type=Path, required=True)
    p.add_argument('--rtools', type=Path, default=Path('C:/rtools45'))
    args = p.parse_args()
    if args.output.exists():
        p.error('Choose a new output file.')
    with tempfile.TemporaryDirectory(prefix='jmwin-') as tmp:
        build(args, Path(tmp))
