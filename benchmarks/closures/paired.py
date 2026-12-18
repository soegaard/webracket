"""Measure two WebRacket builds in pairs and publish a self-contained comparison."""

import argparse
import csv
import hashlib
import itertools
import json
import math
import os
import random
import subprocess
from contextlib import contextmanager
from pathlib import Path
from statistics import median

from measure import execute, instrument, profile, provider_for

ARMS = ('base', 'final')
TIMINGS = ('sustained', 'short', 'first5', 'v8')
METRICS = (*TIMINGS, 'compile', 'bytes', 'objects', 'args')


# in_directory : Path -> context manager
#   Resolve split modules and providers in the matching build directory.
@contextmanager
def in_directory(path):
    previous = Path.cwd()
    os.chdir(path)
    try:
        yield
    finally:
        os.chdir(previous)


# run : Path dict -> dict
#   Check all 36 answers in a fresh Node process before recording its times.
def run(directory, case):
    with in_directory(directory):
        result = execute(case)
    batches = [s['ms'] for s in result['samples']]
    if len(batches) != 36 or not all(math.isfinite(t) and t > 0 for t in batches):
        raise ValueError(f"Invalid batch times for {case['name']}")
    return dict(batches=batches, v8=sum(result['compileMs']))


# samples : dict str -> list
#   Preserve the original batch windows. First-five time is cumulative per process.
def samples(process, metric):
    times = process['batches']
    if metric == 'sustained':
        return times[24:]
    if metric == 'short':
        return times[2:5]
    if metric == 'first5':
        return [sum(times[:5])]
    if metric == 'v8':
        return [process['v8']]
    raise ValueError(metric)


# pairs_for : list str -> list
#   Group the two arms and all batches belonging to one independent pair.
def pairs_for(rows, metric):
    if metric == 'compile':
        return [([a], [b]) for a, b in rows]
    return [tuple(samples(row[arm], metric) for arm in ARMS) for row in rows]


# estimate : list -> tuple
#   Retain the median of each arm's pooled observations for historical comparisons.
def estimate(pairs):
    return tuple(median(v for pair in pairs for v in pair[side]) for side in (0, 1))


# triggered : list float -> bool
#   Repeat a timing only when the unrounded increase strictly exceeds the threshold.
def triggered(pairs, threshold):
    a, b = estimate(pairs)
    return 100 * b > (100 + threshold) * a


# measure : Path dict int int -> dict
#   Shuffle workloads and reverse each pair's execution order in the next round.
def measure(work, cases, rounds, seed):
    if rounds <= 0 or rounds % 2:
        raise ValueError('Use a positive even number of paired rounds')
    rng = random.Random(seed)
    names = list(cases)
    results = {n: [] for n in names}
    if not names:
        return results
    for i in range(rounds):
        rng.shuffle(names)
        for n in names:
            order = (list(results[n][-1])[::-1] if i % 2 else rng.sample(ARMS, 2))
            results[n].append({arm: run(work / arm, cases[n]) for arm in order})
        print(f'Checked {len(names)} workloads, pair {i+1}/{rounds}', flush=True)
    return results


# profile_arm : Path dict -> dict
#   Instrument separate copies after timing and count each shared dependency once.
def profile_arm(directory, cases):
    with in_directory(directory):
        runtime, = Path.cwd().glob('webracket-runtime-*.wasm')
        instrument(runtime.with_suffix('.compact.wat'), 'runtime.probe.wasm', 'runtime')
        providers = set()
        rows = {}
        for n, c in cases.items():
            provider = provider_for(c)
            if provider:
                providers.add(provider)
            counts = profile(c, {})
            if not counts.get('runtime.alloc.struct.$Flonum'):
                raise ValueError(f'Missing clock allocation for {n}')
            binary = Path(n + '.wasm').read_bytes()
            rows[n] = dict(bytes=len(binary), sha256=hashlib.sha256(binary).hexdigest(),
                           objects=sum(v for k, v in counts.items() if '.alloc.' in k) - 1,
                           args=sum(v for k, v in counts.items() if k.endswith('.Args')))
        return dict(cases=rows, runtime=runtime.stat().st_size,
                    providers=sum(p.stat().st_size for p in providers))


# collect : Path str str -> dict
#   Select repeats once, before observing any of their measurements.
def collect(work, baseline, candidate):
    builds = json.loads((work / 'builds.json').read_text())
    cases = {c['name']: c for c in builds['cases']}
    threshold = builds['threshold']
    initial = measure(work, cases, builds['initial_count'], 4792)
    slow = {n: [k for k in TIMINGS if triggered(pairs_for(rows, k), threshold)]
            for n, rows in initial.items()}
    todo = {n: cases[n] for n in cases if slow[n]}
    print('Execution rechecks:', len(todo), *todo, flush=True)
    receipt = dict(baseline=baseline or builds.get('baseline', 'Baseline')[:9],
                   candidate=candidate or builds.get('candidate', 'Final')[:9], racket=builds['racket'],
                   node=subprocess.check_output(['node', '-v'], text=True).strip(),
                   initial_count=builds['initial_count'], repeat_count=builds['repeat_count'],
                   threshold=threshold, names=list(cases), initial=initial, triggers=slow,
                   compile=builds['initial'], compile_repeats=builds['repeats'])
    (work / 'initial.json').write_text(json.dumps(receipt))
    receipt['repeats'] = measure(work, todo, builds['repeat_count'], 4793)
    (work / 'timings.json').write_text(json.dumps(receipt))
    receipt['profiles'] = {a: profile_arm(work / a, cases) for a in ARMS}
    return receipt



# percent : float float -> float or None
#   Report changes from the baseline without inventing a percent for new allocations.
def percent(a, b):
    return 100 * (b / a - 1) if a else (0 if not b else None)


# resamples : int -> iterator
#   Enumerate the initial paired bootstrap. For follow-ups resample whole
#   counterbalanced two-pair blocks, keeping both arms and their batches together.
def resamples(n):
    if n == 4:
        yield from itertools.product(range(n), repeat=n)
    elif n > 4 and n % 2 == 0:
        rng = random.Random(4794)
        for _ in range(4096):
            yield [j for i in rng.choices(range(0, n, 2), k=n // 2) for j in (i, i+1)]
    else:
        raise ValueError(f'Unexpected pair count {n}')


# summarize : list -> dict
#   Include a pointwise 95% interval on the percentage change. For suite totals
#   resample the same round indices across all workloads before summing medians.
def summarize(groups):
    n = len(groups[0])
    if not all(len(g) == n for g in groups):
        raise ValueError('Mismatched paired rounds')

    # total : sequence -> tuple
    #   Sum the workload medians for this draw of process pairs.
    def total(indices):
        points = [estimate([g[i] for i in indices]) for g in groups]
        return tuple(map(sum, zip(*points)))

    a, b = total(range(n))
    changes = sorted(percent(*total(draw)) for draw in resamples(n))
    tail = len(changes) // 40
    return dict(base=a, final=b, pct=percent(a, b), pairs=n,
                low=changes[tail], high=changes[-tail-1])


# sign_probability : list -> float
#   Exact one-sided sign test on independent confirmation pairs, omitting ties.
def sign_probability(pairs):
    differences = [median(b) - median(a) for a, b in pairs]
    slower = sum(x > 0 for x in differences)
    n = sum(x != 0 for x in differences)
    return sum(math.comb(n, k) for k in range(slower, n + 1)) / (2 ** n)


# classify : list -> None
#   Control false positives across all triggered timings with Holm's correction.
#   Never call a regression on the same samples that selected it.
def classify(candidates):
    adjusted = 0
    for i, row in enumerate(sorted(candidates, key=lambda x: x['p'])):
        adjusted = max(adjusted, (len(candidates) - i) * row['p'])
        row['adjusted'] = min(1, adjusted)
        if adjusted <= .05 and row['repeat']['low'] > 0:
            row['status'] = 'Confirmed'
        elif row['repeat']['high'] < 0:
            row['status'] = 'Reversed'
        else:
            row['status'] = 'Inconclusive'


# exact : list -> dict
#   Byte and allocation counts are observations, without timing uncertainty.
def exact(values):
    a, b = values
    return dict(base=a, final=b, pct=percent(a, b),
                status='Unchanged' if a == b else 'Reduced' if b < a else 'Increased')


# report : dict -> dict
#   Keep the initial suite comparable. Repeat only the metrics selected by the screen.
def report(raw):
    names = raw['names']
    rows = {n: {} for n in names}
    totals = {}
    candidates = []
    profiles = raw['profiles']
    for metric in (*TIMINGS, 'compile'):
        builds = metric == 'compile'
        initial = raw['compile' if builds else 'initial']
        repeats = raw['compile_repeats' if builds else 'repeats']
        groups = []
        for n in names:
            pairs = pairs_for(initial[n], metric)
            if len(pairs) != raw['initial_count']:
                raise ValueError(f'Incomplete screen for {n} {metric}')
            groups.append(pairs)
            row = rows[n][metric] = summarize([pairs])
            if triggered(pairs, raw['threshold']):
                if len(repeats.get(n, [])) != raw['repeat_count']:
                    raise ValueError(f'Missing confirmation pairs for {n} {metric}')
                fresh = pairs_for(repeats[n], metric)
                row.update(repeat=summarize([fresh]), p=sign_probability(fresh))
                candidates.append(row)
            elif row['high'] < 0:
                row['status'] = 'Faster'
            elif row['low'] > 0:
                row['status'] = 'Below threshold'
            else:
                row['status'] = 'Inconclusive'
        totals[metric] = summarize(groups)
    classify(candidates)
    for metric in ('bytes', 'objects', 'args'):
        for n in names:
            rows[n][metric] = exact([profiles[a]['cases'][n][metric] for a in ARMS])
        totals[metric] = exact([sum(rows[n][metric][a] for n in names) for a in ARMS])
    for key in ('runtime', 'providers'):
        totals[key] = exact([profiles[a][key] for a in ARMS])
    totals['combined'] = exact([sum(totals[k][a] for k in ('bytes', 'runtime', 'providers'))
                                for a in ARMS])
    meta = {k: raw[k] for k in ('baseline', 'candidate', 'racket', 'node', 'threshold',
                                'initial_count', 'repeat_count')}
    return dict(meta=meta, rows=rows, totals=totals)


# publish : dict Path -> None
#   Write a portable HTML report, flat measurement table and machine-readable summary.
def publish(summary, work):
    payload = json.dumps(summary, allow_nan=False)
    (work / 'summary.json').write_text(payload + '\n')
    template = Path(__file__).with_name('paired.html').read_text()
    (work / 'index.html').write_text(template.replace('REPORT_JSON', payload.replace('<', r'\u003c')))
    with (work / 'comparison.csv').open('w', newline='') as f:
        writer = csv.writer(f)
        columns = ('base', 'final', 'pct', 'low', 'high', 'pairs')
        writer.writerow(['workload', 'metric', *columns, *['repeat_' + k for k in columns],
                         'adjusted_p', 'status'])
        for n, metrics in [*summary['rows'].items(), ('Total', summary['totals'])]:
            for key, row in metrics.items():
                writer.writerow([n, key, *(d.get(k) for d in (row, row.get('repeat', {})) for k in columns),
                                 row.get('adjusted'), row.get('status')])


# main : -> None
#   Measure a new paired build or regenerate a report from its saved samples.
def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('work', type=Path)
    parser.add_argument('--baseline')
    parser.add_argument('--candidate')
    parser.add_argument('--render', action='store_true', help='reuse saved measurements')
    args = parser.parse_args()
    work = args.work.resolve()
    path = work / 'samples.json'
    if args.render:
        raw = json.loads(path.read_text())
    else:
        raw = collect(work, args.baseline, args.candidate)
        path.write_text(json.dumps(raw, allow_nan=False))
    publish(report(raw), work)
    print(work / 'index.html')


if __name__ == '__main__':
    main()
