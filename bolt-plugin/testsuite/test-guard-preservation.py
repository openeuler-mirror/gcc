#!/usr/bin/env python3
# SPDX-License-Identifier: GPL-3.0-or-later
"""Check only the controlled guard-preservation interface on native BOLT."""
import argparse
import hashlib
import json
import os
import shlex
import shutil
import subprocess
import sys
import tempfile
from pathlib import Path


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument('--plugin', required=True)
    parser.add_argument('--work')
    parser.add_argument('--cc')
    parser.add_argument('--real-bolt')
    parser.add_argument('--object')
    parser.add_argument('--guard-object')
    parser.add_argument('--ld', required=True)
    args = parser.parse_args()
    ld_command = shlex.split(args.ld)
    if not ld_command or not shutil.which(ld_command[0]):
        parser.error('cannot resolve --ld executable')
    ld_command[0] = str(Path(shutil.which(ld_command[0])).resolve())
    root = Path(args.work or tempfile.mkdtemp(prefix='guard-check.', dir='.')).resolve()
    root.mkdir(parents=True, exist_ok=True)
    if args.cc:
        cc = shlex.split(args.cc)
        args.object = root / 'input.o'
        args.guard_object = root / 'guard.o'
        main = root / 'input.c'
        guard = root / 'guard.c'
        main.write_text('int __attribute__((noinline)) work(int x) {return x+1;}\n'
                        'int main(void) { return work(1)-2; }\n')
        guard.write_text('int __attribute__((section(".kad.guard.text.fixture")))\n'
                         '__kad_guard_fixture(void) {return 0;}\n'
                         'const int __attribute__((section(".kad.guard.data.fixture")))\n'
                         '__kad_guard_data = 42;\n'
                         '__asm__(".pushsection .kad.guard.empty.fixture,\\"a\\",%progbits\\n"'
                         '        ".popsection\\n"'
                         '        ".pushsection .kad.guard.bss.fixture,\\"aw\\",%nobits\\n"'
                         '        ".zero 4096\\n.popsection");\n')
        for source, obj in ((main, args.object), (guard, args.guard_object)):
            subprocess.run(cc + ['-O0', '-c', str(source), '-o', str(obj)], check=True)
    if not args.object or not args.guard_object:
        parser.error('provide --cc or both input objects')
    records = []
    cases = ['guard-default', 'guard-custom', 'plain-custom',
                 'guard-stripped', 'guard-conflict', 'guard-provider-fails',
                 'guard-incomplete', 'guard-stale', 'guard-subset', 'guard-change']
    if args.real_bolt:
        cases.append('guard-real')
    for name in cases:
        work = root / name
        work.mkdir()
        bin_dir = work / 'bin'
        bin_dir.mkdir()
        output = work / 'app'
        profile = work / 'input.fdata'
        profile.write_text('1 work 0 1 work 0 0 1\n')
        provider = ('#!' + sys.executable + '\nimport json,shutil,sys\n'
                    'a=sys.argv[1:];o=a[a.index("-o")+1];i=a[a.index("-o")-1]\n'
                    'open(' + repr(str(work / 'provider.argv'))
                    + ',"w").write(json.dumps(a))\nshutil.copy(i,o)\n')
        if name in ('guard-provider-fails', 'guard-incomplete', 'guard-stale',
                    'guard-subset', 'guard-change'):
            # Save the real linked input before simulating a failed, incomplete
            # or stale post-link result.  The output must retain these bytes.
            provider = provider.replace('shutil.copy(i,o)',
                                        'shutil.copy(i,' + repr(str(work / 'input.elf')) + ')')
            if name == 'guard-subset':
                provider += "import subprocess;subprocess.run(['objcopy','--remove-section=.kad.guard.data.fixture',i,o],check=True)\n"
            elif name == 'guard-change':
                changed = str(work / 'changed')
                provider += ('import subprocess;open(' + repr(changed) + ",'wb').write(b'abcd');"
                             + "subprocess.run(['objcopy','--update-section'," + repr('.kad.guard.data.fixture=' + changed) + ',i,o],check=True)\n')
            elif name != 'guard-stale':
                provider += "open(o,'wb').write(b'partial')\n"
            if name == 'guard-provider-fails':
                provider += 'sys.exit(9)\n'
            if name == 'guard-stale':
                Path(str(output) + '.bolt').write_bytes(b'stale')
        if name == 'guard-real':
            (bin_dir / 'llvm-bolt').symlink_to(Path(args.real_bolt).resolve(strict=True))
        else:
            (bin_dir / 'llvm-bolt').write_text(provider)
            (bin_dir / 'llvm-bolt').chmod(0o700)
        env = {'PATH': str(bin_dir) + os.pathsep + '/usr/bin:/bin',
               'LANG': 'C', 'LC_ALL': 'C', 'COLLECT_GCC': '/usr/bin/gcc',
               'COLLECT_GCC_OPTIONS': "'-fbolt-use=" + str(profile)
               + "' '-o' '" + str(output) + "'"}
        command = ld_command + ['--plugin', str(Path(args.plugin).resolve()),
                                '--emit-relocs', '-e', 'main', '-o', str(output),
                                str(Path(args.object).resolve())]
        guarded = name.startswith('guard-')
        if guarded:
            command.append(str(Path(args.guard_object).resolve()))
        if name == 'guard-stripped':
            command.append('-s')
        if name == 'guard-real':
            env['COLLECT_GCC_OPTIONS'] += " '-fbolt-option=-reorder-functions=none'"
        if name in ('guard-custom', 'plain-custom', 'guard-conflict'):
            option = ('-skip-funcs=payload' if name == 'guard-conflict'
                      else '-reorder-functions=hfsort+')
            env['COLLECT_GCC_OPTIONS'] += " '-fbolt-option=" + option + "'"
        result = subprocess.run(command, env=env, capture_output=True, timeout=30)
        (work / 'ld.stdout').write_bytes(result.stdout)
        (work / 'ld.stderr').write_bytes(result.stderr)
        called = (work / 'provider.argv').exists()
        skips = []
        if called:
            actual = json.loads((work / 'provider.argv').read_text())
            skips = [arg for arg in actual if arg.startswith('-skip-funcs=')]
        outputs = [Path(str(output) + suffix) for suffix in ('', '.orig', '.bolt')]
        if name == 'guard-real':
            passed = result.returncode == 0 and all(p.is_file() for p in outputs)
        elif name == 'guard-conflict':
            passed = result.returncode > 0 and not called and not outputs[1].exists()
        elif name in ('guard-provider-fails', 'guard-incomplete', 'guard-stale',
                    'guard-subset', 'guard-change'):
            saved = work / 'input.elf'
            passed = (called and result.returncode > 0 and saved.is_file()
                      and output.is_file() and output.read_bytes() == saved.read_bytes()
                      and not outputs[1].exists() and not outputs[2].exists())
        else:
            passed = called and result.returncode == 0 and all(p.is_file() for p in outputs)
            if passed:
                digests = {hashlib.sha256(p.read_bytes()).hexdigest() for p in outputs}
                passed = len(digests) == 1
            passed = passed and skips == (['-skip-funcs=__kad_guard_.+'] if guarded else [])
        records.append(dict(case=name, argv=command, rc=result.returncode,
                            test_double_called=called, real_provider=args.real_bolt if name == 'guard-real' else None,
                            guard_arguments=skips,
                            passed=passed))
        (root / 'results.json').write_text(json.dumps(records, indent=2) + '\n')
    print(json.dumps(dict(checks=len(records), passed=sum(r['passed'] for r in records))))
    return 0 if all(r['passed'] for r in records) else 1


if __name__ == '__main__':
    raise SystemExit(main())
