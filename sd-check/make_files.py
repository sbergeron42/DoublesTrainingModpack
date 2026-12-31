"""Downloads the files the page installs into sd-check/files/ (not committed; hosted with the page) and fills in index.html.
The mod and its partner files come from the mod's latest release. The other plugins stay on the versions we tested together,
pinned by sha256: a changed release stops the script. publish.py runs this, tests the page and puts it online.

    python sd-check/make_files.py          needs gh, signed in
"""
import hashlib
import io
import json
import re
import shutil
import subprocess
import urllib.request
import zipfile
from pathlib import Path

HERE = Path(__file__).resolve().parent
OUT = HERE / 'files'
SITE = 'https://sbergeron42.github.io/DoublesTrainingModpack/'
MOD = 'sbergeron42/DoublesTrainingModpack'
# key: (plugin file, repo, tag, release asset, version shown, sha256, source link)
PINS = {
    'subsdk': ('subsdk9', 'skyline-dev/skyline', 'beta', 'skyline.zip', 'beta of 2026-04-12', '9959ecb13eab6db81a07cee04a789b1905fd605409fc84efeb7ec43da7e29280'),
    'npdm': ('main.npdm', 'skyline-dev/skyline', 'beta', 'skyline.zip', 'beta of 2026-04-12', '09538851176328215eb5fd959fb887511b21b31f3d713f0e14caffc75a95c34a'),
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
}


def gh(*args):
    return subprocess.run(['gh', 'api', *args], check=True, capture_output=True).stdout


def download(repo, asset):
    data = gh('-H', 'Accept: application/octet-stream', 'repos/%s/releases/assets/%d' % (repo, asset['id']))
    if asset.get('digest') and asset['digest'] != 'sha256:' + hashlib.sha256(data).hexdigest():
        raise SystemExit('%s: the download does not match GitHub\'s sha256' % asset['name'])
    return data


def mod_release():
    """The latest release's plugin and partner files, and {first 16 hex digits of sha256: version} for every release."""
    latest = json.loads(gh('repos/%s/releases/latest' % MOD))
    version = latest['tag_name'].lstrip('v')
    files, known = {}, {}
    for key, name in (('dubs', 'libdubs_training_modpack.nro'), ('partner', 'doubles_partner_kits.zip')):
        asset = next((a for a in latest['assets'] if a['name'] == name), None)
        if asset is None:
            raise SystemExit('%s has no %s. Attach it to the release, then run this again.' % (latest['tag_name'], name))
        files[key] = (name, version, MOD, latest['tag_name'], download(MOD, asset))
    for release in json.loads(gh('repos/%s/releases?per_page=100' % MOD)):
        for a in release['assets']:
            if a['name'] == 'libdubs_training_modpack.nro' and not release['draft']:
                sha = (a.get('digest') or '').removeprefix('sha256:') or hashlib.sha256(download(MOD, a)).hexdigest()
                known[sha[:16]] = release['tag_name'].lstrip('v')
    return files, known


def pinned(name, repo, tag, asset, version, pin):
    release = json.loads(gh('repos/%s/releases/tags/%s' % (repo, tag)))
    for a in [a for a in release['assets'] if a['name'] == asset] or [a for a in release['assets'] if a['name'].endswith('.zip')]:
        b = download(repo, a)
        found = [b]
        if a['name'].endswith('.zip'):
            z = zipfile.ZipFile(io.BytesIO(b))
            found = [z.read(i) for i in z.namelist() if i.rsplit('/', 1)[-1] == name]
        for x in found:
            if hashlib.sha256(x).hexdigest().startswith(pin):
                return name, version, repo, tag, x
    # Skyline rebuilds its one "beta" release in place: then use the copy we tested, which the page already hosts.
    try:
        with urllib.request.urlopen('%sfiles/%s/%s' % (SITE, pin[:8], name), timeout=60) as r:
            x = r.read()
        if hashlib.sha256(x).hexdigest().startswith(pin):
            print('%s: the release changed, so the tested copy is kept' % name)
            return name, version, repo, tag, x
    except OSError:
        pass
    raise SystemExit('%s: no file in %s %s matches the pinned sha256 %s' % (name, repo, tag, pin[:16]))


def fill(text, name, value):
    """Replaces `const <name> = {...};` in the page."""
    block = 'const %s = {\n%s};' % (name, ''.join('  %s: %s,\n' % (k, json.dumps(v)) for k, v in value.items()))
    text, n = re.subn(r'const %s = \{.*?\};\n' % name, lambda m: block + '\n', text, count=1, flags=re.S)
    if n != 1:
        raise SystemExit('no %s block in index.html' % name)
    return text


def main():
    """Returns the mod version now in the page."""
    mod, known = mod_release()
    found = {'dubs': mod['dubs'], **{k: pinned(*pin) for k, pin in PINS.items()}, 'partner': mod['partner']}
    shutil.rmtree(OUT, ignore_errors=True)
    files = {}
    for key, (name, version, repo, tag, data) in found.items():
        sha = hashlib.sha256(data).hexdigest()
        # A folder per version, so a page that was already open still finds the files it knows after an update.
        path = sha[:8] + '/' + name
        (OUT / sha[:8]).mkdir(parents=True, exist_ok=True)
        (OUT / path).write_bytes(data)
        # Keep the original direct download URL in sync with the versioned installer.
        if key == 'dubs':
            (OUT / name).write_bytes(data)
        files[key] = {'name': name, 'path': path, 'version': version, 'size': len(data), 'sha': sha, 'source': 'https://github.com/%s/tree/%s' % (repo, tag)}
        print(name, version, len(data), sha[:16])
    (OUT / 'ONLINE-DELUXE-LICENSE.txt').write_bytes(gh('-H', 'Accept: application/vnd.github.raw', 'repos/saad-script/ssbu-online-deluxe/contents/LICENSE?ref=v2.0.0'))
    page = HERE / 'index.html'
    text = fill(page.read_text(encoding='utf-8'), 'MOD_RELEASES', {json.dumps(k): v for k, v in known.items()})
    page.write_text(fill(text, 'FILES', files), encoding='utf-8', newline='\n')
    return files['dubs']['version']


if __name__ == '__main__':
    main()
