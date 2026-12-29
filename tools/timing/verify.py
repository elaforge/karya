#!/usr/bin/env python3
# Copyright 2018 Evan Laforge
# This program is distributed under the terms of the GNU General Public
# License 3.0, see COPYING or http://www.gnu.org/licenses/gpl-3.0.txt

"""Run verify_performance, combine its timing results with per-run metadata,
and collect in timing_dir.
"""

import argparse
import datetime
import json
import os
import re
import socket
import sys
import subprocess


# Run each score this time, to get a range of timing values.
run_times = 6

verify_binary = 'build/opt/verify_performance'
scratch_dir = 'build/verify-timing'

# Write json results to this directory.
timing_dir = 'data/prof/timing'


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--note')
    parser.add_argument(
        '--fail-ok', action='store_true',
        help="If true, it's ok if the verify fails.  Otherwise, I abort,"
            + " because if it's really broken then that might affect timing."
    )
    parser.add_argument('scores', nargs='+')
    args = parser.parse_args()

    run(['bin/mk', verify_binary])
    empty_dir(scratch_dir)
    os.makedirs(timing_dir, exist_ok=True)

    metadata = metadata_json()
    if args.note:
        metadata['note'] = args.note
    timings = []
    for score in args.scores:
        timing = verify(args.fail_ok, score)
        timing.update(metadata)
        timings.append(timing)
    # I want to name files by patch time, so just ls will be in logical time
    # order.
    fn = '%s_run:%s.json' % (metadata['patch']['date'], metadata['run_date'])
    fn = os.path.join(timing_dir, fn)
    with open(fn, 'w') as fp:
        for timing in timings:
            fp.write(json.dumps(timing) + '\n')

def metadata_json():
    patch = parse_json(
        subprocess.run(
            [verify_binary, '--mode=CommitInfo'],
            stdout=subprocess.PIPE,
            check=True).stdout)
    ghc = capture(['ghc', '--numeric-version'])
    # Include cpu because I upgrade laptops and use the old name!
    # TODO linux? use lscpu?
    processor = capture(['sysctl', '-n', 'machdep.cpu.brand_string'])
    processor = ''.join(processor.split())
    hostname = socket.gethostname().split('.')[0]
    return {
        'system': hostname,
        'processor': processor,
        'ghc': ghc,
        'patch': patch,
        'run_date': datetime.datetime.now().isoformat(),
    }

def verify(fail_ok, score):
    gc, cmd = cmdline(score)
    cpus = []
    per_secs = []
    for _ in range(run_times):
        returncode, output = run_output(cmd)
        failed = returncode != 0
        if failed and not fail_ok:
            raise subprocess.CalledProcessError(returncode, cmd)
        timing_fn = os.path.join(scratch_dir, os.path.basename(score) + '.json')
        cpus.append(parse_json(open(timing_fn).read()))
        per_secs.append(parse_events_per_sec(output))
    return {
        'score': score,
        'cpu': merge_dicts(cpus),
        'events_per_sec': merge_dicts(per_secs),
        'gc': parse_gc(open(gc).readlines()),
        'failed': failed,
    }

def parse_events_per_sec(lines):
    """Get events per wall-clock second for each phase, from lines like
    "derive save/x - events: 2098 (13895 / cpu, 18579 / sec)".

    If a phase appears more than once, the last one wins, as it does for
    the cpu times.
    """
    per_sec = {}
    for line in lines:
        m = re.match(
            r'(\w+) .* - events: \d+ \(\d+ / cpu, (\d+) / sec\)', line)
        if m:
            per_sec[m.group(1)] = int(m.group(2))
    return per_sec

def cmdline(score):
    gc = os.path.join(scratch_dir, os.path.basename(score)) + '.gc'
    return gc, [
        verify_binary, '+RTS', '-s' + gc, '-RTS',
        '--out=' + scratch_dir,
        score
    ]

def parse_gc(lines):
    total_alloc = bytes_to_mb(
        extract(lines, r'([0-9.,]+) bytes allocated in the heap'))
    max_alloc = bytes_to_mb(
        extract(lines, r'([0-9.,]+) bytes maximum residency'))
    productivity = float(extract(lines, r'Productivity +([0-9.,]+)%')) / 100
    return {
        'total alloc': total_alloc,
        'max alloc': max_alloc,
        'productivity': productivity,
    }


### util

def parse_json(content):
    return json.loads(content)

def bytes_to_mb(s):
    return float(s.replace(',', '')) / 1024 / 1024
    # return '%.2fmb' % (float(s.replace(',', '')) / 1024 / 1024)

def extract(lines, reg):
    for line in lines:
        m = re.search(reg, line)
        if m:
            return m.group(1)
    raise ValueError('reg %r not found in %s' % (reg, lines))

def merge_dicts(dicts):
    merged = {}
    for k in set.union(*map(set, dicts)):
        merged[k] = list(filter(None, (d.get(k) for d in dicts)))
    return merged

def run(cmd, check=True):
    print('## ' + ' '.join(cmd))
    return subprocess.run(cmd, check=check).returncode

def run_output(cmd):
    """Like 'run', but also return the stdout lines.  They are still printed
    as they arrive."""
    print('## ' + ' '.join(cmd))
    lines = []
    with subprocess.Popen(cmd, stdout=subprocess.PIPE, text=True) as proc:
        for line in proc.stdout:
            sys.stdout.write(line)
            lines.append(line)
    return proc.returncode, lines

def capture(cmd):
    return subprocess.check_output(cmd, text=True).strip()

def empty_dir(dir):
    try:
        fns = os.listdir(dir)
    except FileNotFoundError:
        pass
    else:
        for fn in fns:
            os.remove(os.path.join(dir, fn))
    os.makedirs(dir, exist_ok=True)


if __name__ == '__main__':
    main()
