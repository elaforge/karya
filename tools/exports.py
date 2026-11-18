#!/usr/bin/env python3
# Copyright 2026 Evan Laforge
# This program is distributed under the terms of the GNU General Public
# License 3.0, see COPYING or http://www.gnu.org/licenses/gpl-3.0.txt

"""Print the symbols other modules use from a module, in definition order.

    This is for writing an export list.  It looks at modules which have
    `import qualified A.B.Mod as Mod`, and collects every `Mod.sym` in them.
    Unqualified or renamed imports are not considered.

    Constructors are reported as their type, e.g. `Type(..)`, and record
    fields are reported as themselves.  Symbols which aren't defined at the
    top level of the module, e.g. re-exports, are listed at the end.

    Haddock section headers (`-- * section`) from the source are included,
    but only if they contain at least one used symbol.

    Exports only used by *_test.hs or *_profile.hs modules get a comment.

    Usage: tools/exports.py Cmd/Edit.hs  (or Cmd.Edit)
"""

import os
import re
import sys

hs_extensions = ('.hs', '.hsc')
skip_dirs = {'build', 'dist-newstyle'}
keywords = {
    'import', 'module', 'data', 'newtype', 'type', 'class', 'instance',
    'deriving', 'infixl', 'infixr', 'infix', 'foreign', 'pattern',
}
ident = r"[A-Za-z_][A-Za-z0-9_']*"

test_suffixes = ('_test.hs', '_profile.hs', 'Test.hs')


def main():
    if len(sys.argv) != 2:
        sys.exit(__doc__)
    fname, module = parse_arg(sys.argv[1])
    alias = module.split('.')[-1]
    used = used_symbols(module, alias, fname)
    order, constructors, fields, sections = definitions(fname)

    # Types whose constructors are used must be exported with (..).
    # A constructor with the same name as its type is ambiguous, so assume
    # it's the constructor.
    open_types = {constructors[sym] for sym in used if sym in constructors}
    # {export: set of files using it}
    found = {}
    missing = []
    for sym, users in used.items():
        if sym in constructors:
            typ = constructors[sym]
            found.setdefault(typ + '(..)', set()).update(users)
        elif sym in fields and fields[sym] in open_types:
            found.setdefault(fields[sym] + '(..)', set()).update(users)
        elif sym in open_types:
            found.setdefault(sym + '(..)', set()).update(users)
        elif sym in order:
            found.setdefault(sym, set()).update(users)
        else:
            missing.append(sym)
    symbols = sorted(
        (order[sym.removesuffix('(..)')], sym) for sym in found)
    first = True
    for item in interleave(symbols, sections):
        if item.startswith('--'):
            print(indent + item)
            continue
        comment = ''
        if all(is_test(fname) for fname in found[item]):
            comment = ' -- only used by tests'
        print(indent + ('' if first else ', ') + item + comment)
        first = False
    for sym in sorted(missing):
        print('-- not defined here:', sym)


def interleave(symbols, sections):
    """Merge [(line, sym)] with [(line, level, header)], in line order.
    Drop headers with no symbols before the next header of the same or
    higher level.
    """
    items = sorted(
        [(n, None, sym) for n, sym in symbols]
        + [(n, level, header) for n, level, header in sections],
        key=lambda item: item[0])
    out = []
    for i, (_, level, text) in enumerate(items):
        if level is None:
            out.append(text)
            continue
        for _, next_level, _ in items[i+1:]:
            if next_level is None:
                out.append(text)
                break
            elif next_level <= level:
                break
    return out

indent = '    '

def parse_arg(arg):
    """Return (filename, dotted module name)."""
    if arg.endswith(hs_extensions):
        fname = arg
        module = os.path.splitext(arg)[0].replace('/', '.')
    else:
        module = arg
        base = arg.replace('.', '/')
        fname = next(
            (base + ext for ext in hs_extensions
                if os.path.exists(base + ext)),
            None)
        if fname is None:
            sys.exit('no file for module: ' + arg)
    return fname, module


def is_test(fname):
    return fname.endswith(test_suffixes)


def used_symbols(module, alias, module_fname):
    """Return {sym: set of filenames} for symbols used as alias.sym in
    modules importing module qualified as alias.
    """
    importer = re.compile(
        r'^import\s+qualified\s+' + re.escape(module) + r'\s+as\s+'
        + re.escape(alias) + r'\b', re.MULTILINE)
    # Not preceded by an identifier char or '.', so Other.Mod.sym and
    # SomeMod.sym don't match.
    use = re.compile(
        r"(?<![\w.'])" + re.escape(alias) + r'\.(' + ident + ')')
    used = {}
    for fname in hs_files():
        if os.path.samefile(fname, module_fname):
            continue
        with open(fname) as fp:
            text = fp.read()
        if not importer.search(text):
            continue
        for line in text.split('\n'):
            stripped = line.lstrip()
            # Skip imports and line comments.  I'll still get bogus hits in
            # {- -} comments or strings.
            if stripped.startswith(('import ', '--')):
                continue
            for sym in use.findall(line):
                used.setdefault(sym, set()).add(fname)
    return used


def hs_files():
    for root, dirs, files in os.walk('.'):
        dirs[:] = [
            d for d in dirs if d not in skip_dirs and not d.startswith('.')
        ]
        for f in files:
            if f.endswith(hs_extensions):
                yield os.path.join(root, f)


def definitions(fname):
    """Return ({symbol: line number}, {constructor: type}, {field: type},
    [(line number, level, header)]).

    The line number is the first appearance, which is normally the type
    signature.
    """
    order = {}
    constructors = {}
    fields = {}
    sections = []
    current_type = None
    constructor = re.compile(r'[=|]\s*(' + ident + ')')
    section = re.compile(r'-- (\*+) ')

    def add(sym, n):
        order.setdefault(sym, n)

    with open(fname) as fp:
        lines = fp.read().split('\n')
    for n, line in enumerate(lines):
        m = section.match(line)
        if m:
            sections.append((n, len(m.group(1)), line.rstrip()))
            continue
        if not line or line.startswith(('--', '{-', '#', ' ', '\t', ')')):
            if current_type and line[:1] in (' ', '\t'):
                # Inside a data declaration: constructors and record fields.
                # Drop comments, since "-- |" looks like a constructor.
                code = line.split('--', 1)[0]
                for c in constructor.findall(code):
                    constructors.setdefault(c, current_type)
                m = re.match(r'\s*[{,]\s*(' + ident + r')\s*::', code)
                if m:
                    add(m.group(1), n)
                    fields.setdefault(m.group(1), current_type)
            continue
        current_type = None
        word = line.split()[0]
        if word in keywords:
            m = re.match(
                r'(data|newtype|type|class)\s+(?:family\s+)?'
                r'(?:\(.*?\)\s*=>\s*|' + ident + r'\s*=>\s*)?(' + ident + ')',
                line)
            if m:
                add(m.group(2), n)
                if m.group(1) in ('data', 'newtype'):
                    current_type = m.group(2)
                    # Constructor on the same line: data T = A | B
                    code = line.split('--', 1)[0]
                    for c in constructor.findall(code):
                        constructors.setdefault(c, current_type)
            continue
        if '::' in line:
            # Possibly several: a, b :: T
            lhs = line.split('::', 1)[0]
            for sym in re.findall(ident, lhs):
                add(sym, n)
        elif line.startswith('('):
            # Pattern binding: (a, b) = ...
            lhs = line.split('=', 1)[0]
            for sym in re.findall(ident, lhs):
                add(sym, n)
        else:
            m = re.match(ident, line)
            if m:
                add(m.group(0), n)
    return order, constructors, fields, sections


if __name__ == '__main__':
    main()
