#!/usr/bin/env python3
"""Print haskell modules without an explicit export list."""
import sys

for fn in sys.argv[1:]:
    if fn.endswith(('_test.hs', '_profile.hs')):
        continue
    for line in open(fn):
        if (line.startswith('module ') and line.endswith('where\n')
                and not line.endswith(') where\n')):
            print(fn)
            break
