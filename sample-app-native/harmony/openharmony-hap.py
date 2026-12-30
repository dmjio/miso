#!/usr/bin/env python3
"""Makes an OpenHarmony copy of the unsigned HarmonyOS HAP that hvigor builds.

  openharmony-hap.py IN.hap OUT.hap [BUNDLE]

The emulator in conformance-test.sh runs OpenHarmony, which refuses a HAP built
for HarmonyOS: this marks it as an OpenHarmony app and turns HarmonyOS version
numbers (60000020 is 6.0.0, API 20) into plain API levels. BUNDLE, if given,
replaces the main.lynx.bundle inside.

It also adds a stand-in for libjsvm.so, OpenHarmony's V8 API, which the
emulator's image lacks. PrimJS links to it, but Lynx only calls it to run
JavaScript in V8 instead of PrimJS, which this host does not do. The stand-in's
functions crash if they are called. Needs nm and gcc, on x86_64 Linux.
"""
import hashlib
import json
import os
import subprocess
import sys
import tempfile
import zipfile

RAWFILE = 'resources/rawfile/main.lynx.bundle'
LIBS = 'libs/x86_64/'
VERSIONS = {'minAPIVersion', 'targetAPIVersion', 'compatible', 'target'}
PAGE = 4096


def api_levels(value):
    if isinstance(value, dict):
        return {k: v % 1000 if k in VERSIONS and isinstance(v, int) else api_levels(v)
                for k, v in value.items()}
    if isinstance(value, list):
        return [api_levels(v) for v in value]
    return value


def jsvm_stand_in(hap):
    with tempfile.TemporaryDirectory() as tmp:
        symbols = set()
        for name in hap.namelist():
            if name.startswith(LIBS) and name.endswith('.so'):
                path = os.path.join(tmp, 'lib.so')
                with open(path, 'wb') as f:
                    f.write(hap.read(name))
                out = subprocess.run(['nm', '-D', '--undefined-only', path],
                                     check=True, capture_output=True, text=True).stdout
                symbols |= {word for word in out.split() if word.startswith('OH_JSVM_')}
        source, library = os.path.join(tmp, 'jsvm.c'), os.path.join(tmp, 'libjsvm.so')
        with open(source, 'w') as f:
            f.writelines(f'void {s}(void) {{ __builtin_trap(); }}\n' for s in sorted(symbols))
        subprocess.run(['gcc', '-shared', '-fPIC', '-O2', '-nostdlib', '-Wl,-soname,libjsvm.so',
                        source, '-o', library], check=True)
        print(f'libjsvm.so: standing in for {len(symbols)} functions')
        with open(library, 'rb') as f:
            return f.read()


def add(out, name, data, compress_type=zipfile.ZIP_STORED):
    entry = zipfile.ZipInfo(name)
    entry.compress_type = compress_type
    entry.external_attr = 0o644 << 16
    # Libraries and bytecode that are stored uncompressed are mapped straight
    # from the HAP, so they must start on a page.
    if compress_type == zipfile.ZIP_STORED and name.endswith(('.so', '.abc')):
        pad = -(out.fp.tell() + 30 + len(name.encode())) % PAGE
        if 0 < pad < 4:
            pad += PAGE
        if pad:
            entry.extra = b'\xff\xff' + (pad - 4).to_bytes(2, 'little') + bytes(pad - 4)
    out.writestr(entry, data)


def main():
    if len(sys.argv) not in (3, 4):
        sys.exit(__doc__)
    source, target = sys.argv[1:3]
    replace = {}
    if len(sys.argv) == 4:
        with open(sys.argv[3], 'rb') as f:
            bundle = f.read()
        digest = hashlib.sha256(bundle).hexdigest()
        replace[RAWFILE] = bundle
        replace[RAWFILE + '.sha256'] = f'{digest}  main.lynx.bundle\n'.encode()

    with zipfile.ZipFile(source) as hap, zipfile.ZipFile(target, 'w') as out:
        names = hap.namelist()
        if replace and RAWFILE not in names:
            sys.exit(f'{source} has no {RAWFILE}')
        if not any(n.startswith(LIBS) for n in names):
            sys.exit(f'{source} has no x86_64 libraries, which the emulator needs')
        for info in hap.infolist():
            data = replace.get(info.filename) or hap.read(info)
            if info.filename in ('module.json', 'pack.info'):
                doc = api_levels(json.loads(data))
                if info.filename == 'module.json':
                    doc['app']['compileSdkType'] = 'OpenHarmony'
                data = json.dumps(doc).encode()
            add(out, info.filename, data, info.compress_type)
        if LIBS + 'libjsvm.so' not in names:
            add(out, LIBS + 'libjsvm.so', jsvm_stand_in(hap))


main()
