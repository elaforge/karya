#!/usr/bin/env python3
# Copyright 2018 Evan Laforge
# This program is distributed under the terms of the GNU General Public
# License 3.0, see COPYING or http://www.gnu.org/licenses/gpl-3.0.txt

"""Simple UI to scan the profiling stats as written by timing/verify.py

If this doesn't suffice, probably the next step is sqlite.
"""

import argparse
import collections
import datetime
import json
import os
import socket
import sys
import time


# Read json results from this directory.
timing_dir = 'data/prof/timing'

patch_name_column = True

def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--host', default=socket.gethostname().split('.')[0])
    parser.add_argument('--date')
    parser.add_argument('--run-date')
    parser.add_argument('--scores', action='store_true')
    parser.add_argument(
        '--per-sec', action='store_true',
        help='Also show events per second for each phase.')
    parser.add_argument(
        '--diff', action='store_true',
        help='Show numbers as the change from the previous row.')
    parser.add_argument(
        '--diff-absolute', action='store_true',
        help='Show numbers as the change from the first row.')
    parser.add_argument(
        '--threshold', type=float, default=1,
        help='With --diff or --diff-absolute, omit changes smaller than this'
            ' percent.')
    parser.add_argument(
        '--compare', metavar='COLUMN',
        help='Show only this column, with one column for each score.')
    parser.add_argument('score', nargs='?', default=None)
    args = parser.parse_args()

    timings = read_timings()
    if args.scores:
        for score in sorted(set(t['score'] for t in timings)):
            print(score)
        return

    if args.host:
        timings = [t for t in timings if t['system'] == args.host]
    if args.run_date:
        timings = [t for t in timings if t['run_date'] >= args.run_date]
    if args.date:
        timings = [t for t in timings if t['patch']['date'] >= args.date]
    if args.score:
        timings = [t for t in timings if t['score'] == args.score]
    timings.sort(key=lambda json: json['patch']['date'])
    threshold = (args.diff or args.diff_absolute) and args.threshold

    if args.compare:
        column = dict(ALL_COLUMNS).get(args.compare)
        if column is None:
            raise SystemExit(
                f'unknown column {args.compare!r}, expected one of: '
                + ', '.join(name for name, _ in ALL_COLUMNS))

    systems = sorted(set(t['system'] for t in timings))
    for system in systems:
        if len(systems) > 1:
            print(f'\n{system}:')
        system_timings = [t for t in timings if t['system'] == system]
        if args.compare:
            print(format_compare(
                args.compare, column, threshold, args.diff_absolute,
                system_timings))
            continue
        scores = sorted(set(t['score'] for t in system_timings))
        for score in scores:
            if len(scores) > 1:
                print(f'\n{score}:')
            print(format(
                args.per_sec, threshold, args.diff_absolute,
                [t for t in system_timings if t['score'] == score]
            ))

def read_timings():
    timings = []
    for fn in os.listdir(timing_dir):
        if not fn.endswith('.json'):
            continue
        timings.extend(read(os.path.join(timing_dir, fn)))
    for t in timings:
        # 2021-11-27T18:06:35.543414
        t['run_date'] = utc2local(
            datetime.datetime.fromisoformat(t['run_date']))
        # 2021-11-27T23:20:16Z
        t['patch']['date'] = utc2local(
            datetime.datetime.strptime(t['patch']['date'], "%Y-%m-%dT%H:%M:%SZ")
        )
    return timings

def utc2local(date):
    return date.replace(tzinfo=datetime.UTC).astimezone().isoformat()

COLUMNS = [
    ('patch', lambda t: t['patch']['name'][:64]),
    ('date', lambda t: t['patch']['date'].split('T')[0]),
    ('note', lambda t: t.get('note', '')),
    ('failed', lambda t: 'X' if t.get('failed') else ' '),
    ('max mb', lambda t: t.get('gc', {}).get('max alloc')),
    ('total mb', lambda t: t.get('gc', {}).get('total alloc')),
    ('prod', lambda t: t.get('gc', {}).get('productivity')),
    ('derive', lambda t: t.get('cpu', {}).get('derive')),
    ('lilypond', lambda t: t.get('cpu', {}).get('lilypond')),
    ('perform', lambda t: t.get('cpu', {}).get('perform')),
    # From bench.py.
    ('bench ms', lambda t: format_bench_cpu(t.get('bench'))),
    ('bench mb', lambda t:
        t['bench']['allocated'] / 1024 / 1024 if 'bench' in t else None),
]

# A mean and standard deviation, in milliseconds.
Stdev = collections.namedtuple('Stdev', ['mean', 'stdev'])

def format_bench_cpu(bench):
    if bench is None:
        return None
    return Stdev(bench['cpu'] * 1000, bench['stdev'] * 1000)

PER_SEC_COLUMNS = [
    (phase + '/s', lambda t, phase=phase:
        t.get('events_per_sec', {}).get(phase))
    for phase in ['derive', 'lilypond', 'perform']
]

GHC_COLUMN = ('ghc', lambda t: t['ghc'])

ALL_COLUMNS = COLUMNS + PER_SEC_COLUMNS + [GHC_COLUMN]

# These identify a row in --compare.
ROW_COLUMNS = ['patch', 'date', 'note']

def format(per_sec, threshold, diff_first, timings):
    columns = [
        c for c in COLUMNS
        if c[0] != 'patch' or patch_name_column
    ]
    if per_sec:
        columns += PER_SEC_COLUMNS
    columns.append(GHC_COLUMN)
    timings = sorted(timings, key=lambda t: (t['patch']['date'], t['run_date']))
    return format_table(threshold, diff_first, columns, timings)

def format_compare(name, getter, threshold, diff_first, timings):
    """Show the one column, for every score.  Each row is one (patch, date,
    note), which is presumably one run of tools/timing/all.  If a score was
    run more than once for a row, the last run wins.
    """
    rows = {}
    for t in sorted(timings, key=lambda t: t['run_date']):
        key = tuple(dict(COLUMNS)[c](t) for c in ROW_COLUMNS)
        rows.setdefault(key, {})[t['score']] = t
    rows = [
        row for row in rows.values()
        if any(getter(t) is not None for t in row.values())
    ]
    rows.sort(key=lambda row: min(
        (t['patch']['date'], t['run_date']) for t in row.values()))
    scores = sorted(set(score for row in rows for score in row))
    columns = [
        (c, lambda row, c=c: dict(COLUMNS)[c](next(iter(row.values()))))
        for c in ROW_COLUMNS
        if c != 'patch' or patch_name_column
    ] + [
        (title, lambda row, score=score:
            getter(row[score]) if score in row else None)
        for score, title in zip(scores, short_names(scores))
    ]
    return name + ':\n' + format_table(threshold, diff_first, columns, rows)

def short_names(scores):
    """The basename of each score, or the whole name if that's ambiguous."""
    names = [os.path.basename(score) for score in scores]
    return [
        name if names.count(name) == 1 else score
        for name, score in zip(names, scores)
    ]

def format_table(threshold, diff_first, columns, items):
    """Format columns of (title, item -> value).

    If threshold is not False, show each row after the first as the change
    from the one above, or from the first row if diff_first, omitting changes
    smaller than threshold percent.
    """
    values = [[c[1](t) for c in columns] for t in items]
    rows = []
    for i, row in enumerate(values):
        if threshold is False or i == 0:
            rows.append([format_field(v) for v in row])
        else:
            rows.append([
                diff_field(threshold, prev, v)
                for prev, v in zip(values[0 if diff_first else i-1], row)
            ])
    # Omit empty columns.
    empty = set(
        i for i in range(len(columns))
        if all(not cell_text(row[i]) for row in rows)
    )
    rows.insert(0, [c[0] for c in columns])
    return format_columns(
        [[c for i, c in enumerate(row) if i not in empty] for row in rows]
    )

def format_field(f):
    if f is None:
        return ''
    elif isinstance(f, Stdev):
        return '%.3f±%.3f' % f
    elif isinstance(f, list):
        return format_range(f)
    elif isinstance(f, float):
        return '%.2f' % f
    elif isinstance(f, str):
        return f.strip()
    else:
        raise TypeError(str(f))

def format_range(r):
    if not r:
        return ''
    low, high = min(r), max(r)
    fmt, scale = range_format(low, high)
    return (fmt + '~' + fmt) % (low / scale, high / scale) + suffix(scale)

def range_format(low, high):
    if low > 1000 or high > 1000:
        return '%.1f', 1000
    elif isinstance(low, float):
        return '%.2f', 1
    else:
        return '%d', 1

def suffix(scale):
    return 'k' if scale == 1000 else ''

### diff

def diff_field(threshold, prev, f):
    """Format the change from prev to f.  Non-numbers are shown as-is, as are
    numbers with nothing to compare to.

    Return a cell, which is a string or a list of (text, color) segments.
    """
    if f is None or isinstance(f, str):
        return format_field(f)
    elif isinstance(f, list):
        if not f:
            return ''
        if not isinstance(prev, list) or not prev:
            return format_field(f)
        low, high = min(f), max(f)
        plow, phigh = min(prev), max(prev)
        if not (changed(threshold, plow, low)
                or changed(threshold, phigh, high)):
            return ''
        fmt, scale = range_format(max(low, plow), max(high, phigh))
        lows = signed(fmt, (low - plow) / scale)
        highs = signed(fmt, (high - phigh) / scale)
        if is_zero(lows) and is_zero(highs):
            return ''
        return [lows, ('~', None), highs, (suffix(scale), None)]
    elif isinstance(f, Stdev):
        if not isinstance(prev, Stdev):
            return format_field(f)
        segment = signed('%.3f', f.mean - prev.mean)
        if not changed(threshold, prev.mean, f.mean) or is_zero(segment):
            return ''
        return [segment]
    elif isinstance(f, float):
        if not isinstance(prev, float):
            return format_field(f)
        segment = signed('%.2f', f - prev)
        if not changed(threshold, prev, f) or is_zero(segment):
            return ''
        return [segment]
    else:
        raise TypeError(str(f))

def changed(threshold, prev, val):
    if prev == 0:
        return val != 0
    return abs(val - prev) / abs(prev) * 100 >= threshold

def signed(fmt, diff):
    """A segment with an explicit sign, green for + and red for -.  If it
    rounds to 0 at this precision, it's uncolored and unsigned."""
    text = (fmt.replace('%', '%+')) % diff
    if text.lstrip('+-').strip('0.') == '':
        return (text.lstrip('+-'), None)
    return (text, GREEN if diff > 0 else RED)

def is_zero(segment):
    return segment[1] is None

GREEN = '\x1b[32m'
RED = '\x1b[31m'
RESET = '\x1b[0m'

def cell_text(cell):
    if isinstance(cell, str):
        return cell
    return ''.join(text for text, _ in cell)

def render_cell(cell):
    if isinstance(cell, str):
        return cell
    color = sys.stdout.isatty()
    return ''.join(
        (c + text + RESET) if color and c else text
        for text, c in cell
    )

def format_columns(rows):
    widths = [list(map(len, map(cell_text, r))) for r in rows]
    widths = [max(ws) + 1 for ws in rotate(widths)]
    out = []
    for row in rows:
        out.append(''.join(
            render_cell(cell) + ' ' * (w + 1 - len(cell_text(cell)))
            for w, cell in zip(widths, row)
        ))
    return '\n'.join(out)

def rotate(rows):
    cols = []
    for i in range(max(map(len, rows))):
        cols.append([row[i] for row in rows if i < len(row)])
    return cols

def read(fn):
    return [json.loads(line) for line in open(fn)]

if __name__ == '__main__':
    main()
