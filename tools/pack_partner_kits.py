"""Packs the partner kit files for a release as doubles_partner_kits.zip (TAIGA-1-US-15).

    python tools/pack_partner_kits.py <partner folder> [-o doubles_partner_kits.zip]

<partner folder> is an SD card's ultimate/TrainingModpack/partner (or a copy): its hurt/<kind>.bin and kit/<kind>.kit
files go in the zip as hurt/... and kit/...; nothing else does. The same files always give the same bytes (sorted names,
fixed dates), so a release whose kits didn't change has the same SHA-256 and the updater doesn't download them again.

Attach the zip to the GitHub release next to libdubs_training_modpack.nro. The updater installs it into
sd:/ultimate/TrainingModpack/partner/ and records its SHA-256 in partner/kits.sha256."""
import argparse
import hashlib
import re
import sys
import zipfile
from pathlib import Path

DIRS = {'hurt': '.bin', 'kit': '.kit'}  # the same rule as src/common/kits_bundle.rs


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument('partner')
    ap.add_argument('-o', '--out', default='doubles_partner_kits.zip')
    a = ap.parse_args()
    root = Path(a.partner)
    files = []
    for d, ext in DIRS.items():
        for p in sorted((root / d).glob('*' + ext)):
            if re.fullmatch(r'\d{1,4}', p.stem):
                files.append(('%s/%s' % (d, p.name), p.read_bytes()))
            else:
                print('skipped', p, file=sys.stderr)
    if not files:
        sys.exit('no kit files under %s' % root)
    with zipfile.ZipFile(a.out, 'w') as z:
        for name, data in files:
            info = zipfile.ZipInfo(name, date_time=(1980, 1, 1, 0, 0, 0))
            info.compress_type = zipfile.ZIP_DEFLATED
            info.external_attr = 0o644 << 16
            z.writestr(info, data, compresslevel=9)
    data = Path(a.out).read_bytes()
    print('%s: %d files (%s hurt, %s kit), %d bytes, sha256 %s' % (
        a.out, len(files), sum(n.startswith('hurt/') for n, _ in files), sum(n.startswith('kit/') for n, _ in files),
        len(data), hashlib.sha256(data).hexdigest()))


if __name__ == '__main__':
    main()
