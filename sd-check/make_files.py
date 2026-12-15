"""Downloads the files the page installs from their official releases into sd-check/files/ (not committed; hosted with the page)
and writes the FILES block in index.html. Every file is pinned by sha256: a changed release stops the script.

    python sd-check/make_files.py          needs gh, signed in
"""
import hashlib
import io
import json
import re
import subprocess
import zipfile
from pathlib import Path

HERE = Path(__file__).resolve().parent
OUT = HERE / 'files'
# key: (plugin file, repo, tag, release asset, version shown, sha256, source link)
PINS = {
    'dubs': ('libdubs_training_modpack.nro', 'sbergeron42/DoublesTrainingModpack', 'v2.0.0', 'libdubs_training_modpack.nro', '2.0.0',
             '2ce75baf071ff74c202a92aee1c39e514659f4c26f0487435cad87c88eaeff83'),
    'manager': ('libssbu_pia_manager.nro', 'project-ultelier/ssbu-pia-interface', 'v2.0.0', 'libssbu_pia_manager.nro', '2.0.0',
                '51a98fdbc1a82a199858131298630f468a7d4addab4fa51537cee353553b5d34'),
    'deluxe': ('libssbu_online_deluxe.nro', 'saad-script/ssbu-online-deluxe', 'v2.0.0', 'libssbu_online_deluxe.nro', '2.0.0',
               '2f6775e138c8cbf33cd41c14a68b1705d4e47417d97662772487e39584aedc43'),
    'sync': ('libssbusync.nro', 'project-ultelier/smash-ultelier', 'v2.0.0', 'ssbusync.zip', '2.0.0',
             '71d06c8d92cec6f9bcccfd3361ffee6e9467c07ce36cb2f86799de6f04d6cd0b'),
    'nro': ('libnro_hook.nro', 'ultimate-research/nro-hook-plugin', 'v0.4.0', 'libnro_hook.nro', '0.4.0',
            'ca7aec03aee49fea539dcb92569fea5bc5389f77377ba2a30e4d0b7ebd0255e6'),
    'param': ('libparam_hook.nro', 'ultimate-research/params-hook-plugin', 'v13.0.5', 'libparam_hook.nro', '13.0.5',
              '3ed7a2945084176cbb7742d99878f1e8d3a0992feb0fef74be2cfbc68ac8fb88'),
    'smashline': ('libsmashline_plugin.nro', 'HDR-Development/smashline', 'v1.6.7', 'libsmashline_plugin.nro', '1.6.7', 'd472c596ea7aec69'),
    'imgui': ('libimgui_smash.nro', 'Coolsonickirby/imgui-smash', 'v1.0.0', 'libimgui_smash.nro', '1.0.0', '61e19e1b593826b1'),
    'partner': ('doubles_partner_kits.zip', 'sbergeron42/DoublesTrainingModpack', 'v2.0.0', 'doubles_partner_kits.zip', '2.0.0', 'e8b41280'),
}


def gh(*args):
    return subprocess.run(['gh', 'api', *args], check=True, capture_output=True).stdout


def main():
    OUT.mkdir(exist_ok=True)
    files = {}
    for key, (name, repo, tag, asset, version, pin) in PINS.items():
        release = json.loads(gh('repos/%s/releases/tags/%s' % (repo, tag)))
        candidates = [a for a in release['assets'] if a['name'] == asset] or [a for a in release['assets'] if a['name'].endswith('.zip')]
        data = None
        for a in candidates:
            b = gh('-H', 'Accept: application/octet-stream', 'repos/%s/releases/assets/%d' % (repo, a['id']))
            found = [b]
            if a['name'].endswith('.zip') and not name.endswith('.zip'):
                z = zipfile.ZipFile(io.BytesIO(b))
                found = [z.read(i) for i in z.namelist() if i.rsplit('/', 1)[-1] == name]
            data = next((x for x in found if hashlib.sha256(x).hexdigest().startswith(pin)), data)
        if data is None:
            raise SystemExit('%s: no file in %s %s matches the pinned sha256 %s' % (name, repo, tag, pin[:16]))
        (OUT / name).write_bytes(data)
        files[key] = {'name': name, 'version': version, 'size': len(data), 'sha': hashlib.sha256(data).hexdigest(),
                      'source': 'https://github.com/%s/tree/%s' % (repo, tag)}
        print(name, version, len(data), files[key]['sha'][:16])
    (OUT / 'ONLINE-DELUXE-LICENSE.txt').write_bytes(gh('-H', 'Accept: application/vnd.github.raw', 'repos/saad-script/ssbu-online-deluxe/contents/LICENSE?ref=v2.0.0'))
    page = HERE / 'index.html'
    text = page.read_text(encoding='utf-8')
    block = 'const FILES = {\n' + ''.join('  %s: %s,\n' % (k, json.dumps(v)) for k, v in files.items()) + '};'
    text, n = re.subn(r'const FILES = \{\n.*?\n?\};', lambda m: block, text, count=1, flags=re.S)
    if n != 1:
        raise SystemExit('no FILES block in index.html')
    page.write_text(text, encoding='utf-8', newline='\n')


if __name__ == '__main__':
    main()
