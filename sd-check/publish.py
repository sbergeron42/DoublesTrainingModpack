"""Puts the mod's latest release on the SD card page (https://sbergeron42.github.io/DoublesTrainingModpack/).

    python sd-check/publish.py             gets the release, tests the page, asks, then publishes
    python sd-check/publish.py --check     stops before publishing
    python sd-check/publish.py --yes       publishes without asking
    python sd-check/publish.py --ci        the same, with only the tests that need no extra plugin files

GitHub runs it with --ci after each release (.github/workflows/installer-page.yml); by hand it's for changes to the page itself.
A release needs libdubs_training_modpack.nro and doubles_partner_kits.zip attached. Needs gh (signed in), git and
node. Nothing goes online unless every test passes. The page is the gh-pages branch; this never touches another branch.
"""
import argparse
import os
import shutil
import subprocess
import sys
import tempfile
import time
import urllib.request
from pathlib import Path

import make_files

HERE = Path(__file__).resolve().parent
SITE = make_files.SITE
PAGE = ['index.html', 'auto-install.svg']                # the button is the one in the README and the release notes
REPO = 'https://github.com/%s.git' % make_files.MOD
# Real plugin files for the tests: other projects' files, so they aren't in the repo.
FIXTURES = Path(os.environ.get('SD_CHECK_FIXTURES', HERE.parent.parent / 'sd-check-fixtures'))


def git(where, *args):
    return subprocess.run(['git', '-C', str(where), *args], check=True, capture_output=True, text=True).stdout.strip()


def same_online(path):
    try:
        with urllib.request.urlopen(SITE + path + '?t=%d' % time.time(), timeout=60) as r:
            return r.read() == ((HERE / path).read_bytes())
    except OSError:
        return False


def main():
    ap = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    ap.add_argument('--check', action='store_true')
    ap.add_argument('--yes', action='store_true')
    ap.add_argument('--ci', action='store_true')
    args = ap.parse_args()
    if not args.ci and not (FIXTURES / 'rel').is_dir():
        sys.exit('No test files at %s. Set SD_CHECK_FIXTURES to their folder.' % FIXTURES)

    version = make_files.main()
    folders = [] if args.ci else [str(FIXTURES / 'rel'), str(FIXTURES)]
    if subprocess.run(['node', str(HERE / 'test.mjs'), *folders]).returncode:
        sys.exit('A test failed. Nothing was published.')

    with tempfile.TemporaryDirectory(ignore_cleanup_errors=True) as tmp:
        site = Path(tmp) / 'site'
        subprocess.run(['git', 'clone', '-q', '--depth', '1', '-b', 'gh-pages', '-c', 'core.autocrlf=false', REPO, str(site)], check=True)
        for key in ('user.name', 'user.email'):
            git(site, 'config', key, git(HERE, 'config', key))
        # Files of earlier versions stay, for pages that are still open.
        for name in PAGE:
            shutil.copy2(HERE / name, site / name)
        shutil.copytree(HERE / 'files', site / 'files', dirs_exist_ok=True)
        git(site, 'add', '-A')
        changes = git(site, 'diff', '--cached', '--name-status')
        if not changes:
            print('The page already has version %s and is up to date.' % version)
            return
        print('\nTo publish, with version %s of the mod:\n%s' % (version, changes))
        if args.check:
            return
        if not (args.yes or args.ci) and input('\nPublish? [y/N] ').strip().lower() != 'y':
            sys.exit('Nothing was published.')
        git(site, 'commit', '-q', '-m', 'SD card page: version %s of the mod' % version)
        git(site, 'push', '-q', 'origin', 'gh-pages')

    paths = PAGE + [p.relative_to(HERE).as_posix() for p in (HERE / 'files').rglob('*') if p.is_file()]
    end = time.time() + 600
    while paths and time.time() < end:
        paths = [p for p in paths if not same_online(p)]
        if paths:
            time.sleep(10)
    if paths:
        sys.exit('Pushed, but after 10 minutes these are not online yet: ' + ', '.join(paths))
    print('Online: ' + SITE)
    print('Commit sd-check/index.html here too, so the source matches the page.')


if __name__ == '__main__':
    main()
