"""Build and (only with --publish) publish a Doubles Training Modpack release that the in-game auto-update can offer.

    python tools/release.py v1.2.0-beta.1 --partner <partner folder> [--notes notes.md] [--publish]
    python tools/release.py v1.2.0 --no-kits ...

Without --publish it is a dry run: it builds, checks and lays out dist/<tag>/, then prints what it would publish.
With --publish it creates the GitHub release as a draft, checks GitHub's digests against the local files, and only then
makes it public. It never pushes, merges or moves a tag: the commit must already be on GitHub.

What it guards (each one is a way testers' consoles would go wrong):
- The plugin is built with DTM_RELEASE_TAG equal to the release tag. A mismatch makes every console offer the update
  again at each launch (the installed build still thinks it's older).
- DTM_RELEASES_URL is unset and no test feature is on, so the build checks GitHub and isn't a test build (a test build
  never checks). The binary is checked for the GitHub URL and its tag, and against the local test address.
- The tag is newer than every published release, in the updater's own order (semver: v1.2.0-beta.10 after
  v1.2.0-beta.9, v1.2.0 after its betas). A tag that isn't newer would never be offered.
- A tag with a pre-release part (v1.2.0-beta.1) becomes a GitHub pre-release: only Auto-Update = Beta sees it.
- The working tree is clean and HEAD is on GitHub, so the release's tag points at exactly what was built.
- The kits zip is packed with tools/pack_partner_kits.py from the same partner folder that goes into the tester zip.

dist/<tag>/ gets: libdubs_training_modpack.nro, doubles_partner_kits.zip, DoublesTrainingMod-<tag>.zip (SD card layout,
for a first install by hand: consoles on a build without the updater), SHA256SUMS.txt.
"""
import argparse
import hashlib
import json
import os
import re
import shutil
import subprocess
import sys
import time
import zipfile
from pathlib import Path

REPO = 'sbergeron42/DoublesTrainingModpack'
GITHUB_URL = b'api.github.com/repos/sbergeron42/DoublesTrainingModpack'
PLUGIN = 'libdubs_training_modpack.nro'
KITS = 'doubles_partner_kits.zip'
SD_PLUGIN = 'atmosphere/contents/01006A800016E000/romfs/skyline/plugins/' + PLUGIN
SD_PARTNER = 'ultimate/TrainingModpack/partner'
ROOT = Path(__file__).resolve().parent.parent
FIXED_TIME = (1980, 1, 1, 0, 0, 0)


def fail(msg):
    sys.exit('release: STOP: ' + msg)


def run(cmd, **kw):
    return subprocess.run(cmd, cwd=ROOT, check=True, text=True, capture_output=True, **kw).stdout


def sha256(path):
    return hashlib.sha256(Path(path).read_bytes()).hexdigest()


# The updater's order (src/common/release.rs Version): numbers, then release after pre-release, then the pre-release
# parts one by one, numbers as numbers and before words, a longer list after its own prefix.
TAG_RE = re.compile(r'^v(\d+)\.(\d+)\.(\d+)(?:-([0-9A-Za-z]+(?:\.[0-9A-Za-z]+)*))?$')


def version(tag):
    m = TAG_RE.match(tag)
    if not m:
        return None
    pre = m.group(4)
    parts = [(0, int(p), '') if p.isdigit() else (1, 0, p) for p in pre.split('.')] if pre else []
    return (int(m.group(1)), int(m.group(2)), int(m.group(3))), pre is None, parts


def gh_json(path):
    return json.loads(run(['gh', 'api', path]))


def published_releases():
    """Every release, drafts included (the caller filters)."""
    return gh_json('repos/%s/releases?per_page=100' % REPO)


def leaked_test_url(data):
    """A DTM_RELEASES_URL test address in the binary: a private-network URL, or a local one with a release list. (The
    dialogs' own pages use http://localhost/ok and the like, which are fine.)"""
    url = rb'[^\x00\s"\']*'  # the rest of a URL in the binary
    m = re.search(rb'https?://(?:192\.168\.|10\.\d|172\.(?:1[6-9]|2\d|3[01])\.)' + url, data) or re.search(
        rb'https?://(?:localhost|127\.0\.0\.1)' + url[:-1] + rb'*?releases' + url, data)
    return m.group().decode(errors='replace') if m else None


def build(tag):
    env = dict(os.environ, DTM_RELEASE_TAG=tag)
    env.pop('DTM_RELEASES_URL', None)
    print('building %s (cargo skyline build --release, no features) ...' % tag, flush=True)
    p = subprocess.run(['cargo', 'skyline', 'build', '--release'], cwd=ROOT, env=env, text=True, capture_output=True)
    if p.returncode != 0:
        print(p.stdout[-3000:], p.stderr[-3000:])
        fail('the build failed')
    nro = ROOT / 'target/aarch64-skyline-switch/release' / PLUGIN
    data = nro.read_bytes()
    if data[0x10:0x14] != b'NRO0':
        fail('the build output is not an NRO')
    if GITHUB_URL not in data:
        fail("the plugin doesn't contain the GitHub release URL: the updater isn't in this build")
    if tag.encode() not in data:
        fail("the plugin doesn't contain its tag %s" % tag)
    if leaked_test_url(data):
        fail('the plugin points at a local test server (DTM_RELEASES_URL leaked into the build): %r' % leaked_test_url(data))
    return nro


def zip_dir_entries(z, src_dir, arc_prefix):
    for path in sorted(p for p in Path(src_dir).rglob('*') if p.is_file()):
        info = zipfile.ZipInfo(arc_prefix + path.relative_to(src_dir).as_posix(), FIXED_TIME)
        info.compress_type = zipfile.ZIP_DEFLATED
        z.writestr(info, path.read_bytes(), compresslevel=9)


def main():
    ap = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    ap.add_argument('tag')
    ap.add_argument('--partner', help='partner folder (hurt/ and kit/) shipped with this release')
    ap.add_argument('--no-kits', action='store_true', help='release without partner kit files')
    ap.add_argument('--notes', help='release notes (Markdown file)')
    ap.add_argument('--publish', action='store_true', help='create the GitHub release (otherwise a dry run)')
    a = ap.parse_args()

    tag = a.tag
    new = version(tag)
    if not new:
        fail('tag %r is not vMAJOR.MINOR.PATCH or vMAJOR.MINOR.PATCH-pre.parts' % tag)
    prerelease = not new[1]
    if bool(a.partner) == bool(a.no_kits):
        fail('pass --partner <folder> or --no-kits')
    if a.partner and not ((Path(a.partner) / 'hurt').is_dir() and (Path(a.partner) / 'kit').is_dir()):
        fail('%s has no hurt/ and kit/ folders' % a.partner)

    # The source: clean, and on GitHub.
    if run(['git', 'status', '--porcelain', '--untracked-files=no']).strip():
        fail('the working tree has uncommitted changes')
    head = run(['git', 'rev-parse', 'HEAD']).strip()
    on_github = subprocess.run(['gh', 'api', 'repos/%s/commits/%s' % (REPO, head)], cwd=ROOT, capture_output=True)
    if on_github.returncode != 0:
        msg = 'HEAD %s is not on GitHub: push its branch first' % head[:10]
        if a.publish:
            fail(msg)
        print('release: NOTE (dry run): ' + msg)

    # The tag: new, and newer than everything published.
    releases = published_releases()
    for r in releases:
        if r['tag_name'] == tag:
            fail('a release %s already exists (%s)' % (tag, 'draft' if r['draft'] else 'published'))
    shown = [r for r in releases if not r['draft'] and version(r['tag_name'])]
    newest = max(shown, key=lambda r: version(r['tag_name']), default=None)
    if newest and not version(tag) > version(newest['tag_name']):
        fail('%s is not newer than the published %s in the updater\'s order: no console would be offered it'
             % (tag, newest['tag_name']))
    print('tag %s (%s), newer than the newest published %s; commit %s' % (
        tag, 'pre-release: Auto-Update = Beta only' if prerelease else 'release: Auto-Update = Stable and Beta',
        newest['tag_name'] if newest else '(none)', head[:10]))

    # Build and lay out dist/<tag>/.
    nro = build(tag)
    dist = ROOT / 'dist' / tag
    shutil.rmtree(dist, ignore_errors=True)
    dist.mkdir(parents=True)
    shutil.copyfile(nro, dist / PLUGIN)
    assets = [dist / PLUGIN]
    if a.partner:
        out = run([sys.executable, str(ROOT / 'tools/pack_partner_kits.py'), a.partner, '-o', str(dist / KITS)])
        print(out.strip())
        assets.append(dist / KITS)
    sd_zip = dist / ('DoublesTrainingMod-%s.zip' % tag)
    with zipfile.ZipFile(sd_zip, 'w') as z:
        info = zipfile.ZipInfo('sd/' + SD_PLUGIN, FIXED_TIME)
        info.compress_type = zipfile.ZIP_DEFLATED
        z.writestr(info, (dist / PLUGIN).read_bytes(), compresslevel=9)
        if a.partner:
            for d in ('hurt', 'kit'):
                zip_dir_entries(z, Path(a.partner) / d, 'sd/%s/%s/' % (SD_PARTNER, d))
    assets.append(sd_zip)
    sums = ''.join('%s  %s\n' % (sha256(p), p.name) for p in assets)
    (dist / 'SHA256SUMS.txt').write_text(sums)
    print(sums, end='')

    notes = Path(a.notes).read_text(encoding='utf-8') if a.notes else 'Doubles Training Modpack %s (commit %s).' % (tag, head[:10])
    cmd = ['gh', 'release', 'create', tag, *[str(p) for p in assets], '--repo', REPO, '--target', head,
           '--title', tag, '--draft', '--notes', notes] + (['--prerelease'] if prerelease else [])
    if not a.publish:
        shown_cmd = ' '.join('<notes>' if c == notes else c for c in cmd)
        print("\nDRY RUN: nothing published. With --publish it would run:\n  %s\nthen check GitHub's digests against "
              'SHA256SUMS.txt and publish the draft.' % shown_cmd)
        return

    print('creating the draft release ...', flush=True)
    run(cmd)
    want = {p.name: (p.stat().st_size, sha256(p)) for p in assets}
    for attempt in range(10):
        # A draft has no tag yet, so it is found in the list, not by tag.
        r = next(x for x in published_releases() if x['tag_name'] == tag)
        got = {x['name']: (x['size'], (x.get('digest') or '').removeprefix('sha256:')) for x in r['assets']}
        if all(got.get(n, (None, ''))[1] for n in want):
            break
        time.sleep(3)
    bad = [n for n in want if got.get(n) != want[n]]
    if bad:
        fail('the draft %s has wrong or missing assets %s (left as a draft; delete it on GitHub)' % (tag, bad))
    run(['gh', 'release', 'edit', tag, '--repo', REPO, '--draft=false'] + (['--prerelease'] if prerelease else []))
    print('published %s: %s' % (tag, r['html_url'].replace('/untagged-', '/tag/')))


if __name__ == '__main__':
    main()
