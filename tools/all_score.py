#!/usr/bin/env python3
# Copyright 2026 Evan Laforge
# This program is distributed under the terms of the GNU General Public
# License 3.0, see COPYING or http://www.gnu.org/licenses/gpl-3.0.txt

'''Print all scores below a directory.'''

import argparse, sys, os, gzip

not_score = ('.ky', '.repl', '.ly', '.pdf')

def main():
    parser = argparse.ArgumentParser()
    parser.add_argument('--exclude-last', action='store_true')
    parser.add_argument('dir', nargs='+')
    args = parser.parse_args()
    for root in args.dir:
        for dir, dirs, fnames in os.walk(root):
            if '.git' in dirs:
                dirs.remove('.git')
            for fname in fnames:
                fname = os.path.join(dir, fname)
                if fname.endswith(not_score):
                    continue
                if args.exclude_last and fname.endswith('.last'):
                    continue
                if is_score(fname):
                    print(fname)

def is_score(fn):
    try:
        with gzip.GzipFile(fn) as fp:
            # From Cmd.Serialize.scoreMagic
            # TODO I should have a haskell program for this.
            return fp.read(4) == b'scor'
    except gzip.BadGzipFile:
        return False

if __name__ == '__main__':
    main()
