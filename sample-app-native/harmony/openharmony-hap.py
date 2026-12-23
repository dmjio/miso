#!/usr/bin/env python3
"""Makes an OpenHarmony copy of the unsigned HarmonyOS HAP that hvigor builds.

  openharmony-hap.py IN.hap OUT.hap [BUNDLE]

The emulator in conformance-test.sh runs OpenHarmony, which refuses a HAP built
for HarmonyOS: this marks it as an OpenHarmony app and turns HarmonyOS version
numbers (60000020 is 6.0.0, API 20) into plain API levels. BUNDLE, if given,
replaces the main.lynx.bundle inside.
"""
import hashlib
import json
import sys
import zipfile

RAWFILE = 'resources/rawfile/main.lynx.bundle'
VERSIONS = {'minAPIVersion', 'targetAPIVersion', 'compatible', 'target'}
PAGE = 4096


def api_levels(value):
    if isinstance(value, dict):
        return {k: v % 1000 if k in VERSIONS and isinstance(v, int) else api_levels(v)
                for k, v in value.items()}
    if isinstance(value, list):
        return [api_levels(v) for v in value]
    return value


def main():
    source, target = sys.argv[1:3]
    replace = {}
    if len(sys.argv) > 3:
        with open(sys.argv[3], 'rb') as f:
            bundle = f.read()
        digest = hashlib.sha256(bundle).hexdigest()
        replace[RAWFILE] = bundle
        replace[RAWFILE + '.sha256'] = f'{digest}  main.lynx.bundle\n'.encode()

    with zipfile.ZipFile(source) as hap, zipfile.ZipFile(target, 'w') as out:
        names = hap.namelist()
        if replace and RAWFILE not in names:
            sys.exit(f'{source} has no {RAWFILE}')
        if not any(n.startswith('libs/x86_64/') for n in names):
            sys.exit(f'{source} has no x86_64 libraries, which the emulator needs')
        for info in hap.infolist():
            data = replace.get(info.filename, hap.read(info))
            if info.filename in ('module.json', 'pack.info'):
                doc = api_levels(json.loads(data))
                if info.filename == 'module.json':
                    doc['app']['compileSdkType'] = 'OpenHarmony'
                data = json.dumps(doc).encode()
            entry = zipfile.ZipInfo(info.filename, info.date_time)
            entry.compress_type = info.compress_type
            entry.external_attr = info.external_attr
            # Libraries and bytecode that are stored uncompressed are mapped
            # straight from the HAP, so they must start on a page.
            if info.compress_type == zipfile.ZIP_STORED and info.filename.endswith(('.so', '.abc')):
                start = out.fp.tell() + 30 + len(info.filename.encode())
                pad = -start % PAGE
                if 0 < pad < 4:
                    pad += PAGE
                if pad:
                    entry.extra = b'\xff\xff' + (pad - 4).to_bytes(2, 'little') + bytes(pad - 4)
            out.writestr(entry, data)


main()
