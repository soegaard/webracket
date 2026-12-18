"""Measure and verify a common batch on WebRacket, Hoot and native Racket."""

import csv
from datetime import date
from html import escape
import json
import math
import os
from pathlib import Path
import platform
import re
from statistics import geometric_mean, median
import subprocess
import sys

from measure import execute, profile, provider_for
from profile_wat import instrument

HERE = Path(__file__).resolve().parent
ENGINES = ('web', 'hoot', 'native')


# checked : list, dict, dict -> str
#   Compare the complete result list, including both warmup batches.
def checked(command, case, env=None):
    run = subprocess.run(command, env=env, capture_output=True, text=True, timeout=240)
    if run.returncode or run.stdout.strip() != case['expected']:
        raise ValueError(f"{case['name']} failed in {command[0]}: {run.stderr[:1500]} "
                         f"expected {case['expected'][:160]}, got {run.stdout[:160]}")
    return run.stderr


# native_run : Path, dict, bool -> list
#   Run an already compiled Racket module, with a separate allocation probe.
def native_run(racket, case, probe=False):
    log = checked([racket, '-t', case['name'] + '.zo'], case,
                  dict(os.environ, BENCH_NATIVE_BYTES='1') if probe else
                  {k: v for k, v in os.environ.items() if k != 'BENCH_NATIVE_BYTES'})
    values = [line[7:] for line in log.splitlines() if line.startswith('SAMPLE ')]
    return list(map(int if probe else float, values))


# hoot_run : Path, dict, bool -> dict
#   Use the same JS driver for the original and instrumented Wasm files.
def hoot_run(root, case, probe=False):
    wasm = 'hoot.probe.wasm' if probe else case['name'] + '.hoot.wasm'
    helpers = Path.cwd() / 'helpers' if probe else root / 'reflect-wasm'
    log = checked(['node', HERE / 'measure-hoot.cjs', root, wasm, helpers], case)
    line, = [s for s in log.splitlines() if s.startswith('BENCH ')]
    return json.loads(line[6:])


# instrument_hoot : Path, Path, str -> None
#   Count dynamic array and struct constructors in a separate flat WAT copy.
def instrument_hoot(source, destination, tag):
    text = subprocess.check_output(['wasm-tools', 'print', source], text=True)
    counters = {}

    # before : re.Match -> str
    #   Insert a stack-neutral counter before each constructor.
    def before(match):
        kind, ty = match.groups()
        name = counters.setdefault(kind + '.' + ty, f'$alloc{len(counters)}')
        return f'    global.get {name} i64.const 1 i64.add global.set {name}\n' + match[0]

    text, sites = re.subn(r'(?m)^ +(struct|array)\.new(?:_\w+)? +([^ )\n]+)', before, text)
    if sites != len(re.findall(r'(?m)^ +(?:struct|array)\.new', text)) or not sites:
        raise ValueError(f'Unrecognized constructor in {source}')
    globals_ = ''.join(f'(global {v} (export "bench:{tag}.{k}") (mut i64) (i64.const 0))\n'
                       for k, v in counters.items())
    data = text.rstrip()[:-1] + globals_ + ')'
    subprocess.run(['wasm-tools', 'parse', '-o', destination, '-'], input=data, text=True, check=True)
    subprocess.run(['wasm-tools', 'validate', destination], check=True)


# allocations : list, dict, Path, Path, Path -> None
#   Keep native estimated bytes separate from Wasm GC constructor counts.
def allocations(cases, rows, runtime, hoot, racket):
    instrument(runtime.with_suffix('.compact.wat'), 'runtime.probe.wasm', 'runtime')
    if any('hoot' in row for row in rows.values()):
        Path('helpers').mkdir()
        for module in ('reflect', 'wtf8'):
            file = module + '.wasm'
            instrument_hoot(hoot / 'reflect-wasm' / file, Path('helpers') / file, module)
    for case in cases:
        name = case['name']
        row = rows[name]
        counts = profile(case, row['web'])
        if not counts.get('runtime.alloc.struct.$Flonum'):
            raise ValueError(f'Missing opening timer box for {name}')
        row['web']['closures'] = sum(v for k, v in counts.items() if '.closure.' in k)
        row['web']['args'] = sum(v for k, v in counts.items() if k.endswith('.Args'))
        row['web']['objects'] = sum(v for k, v in counts.items() if '.alloc.' in k) - 1
        native = native_run(racket, case, True)
        if len(native) != case['batches'] or min(native) < 0:
            raise ValueError(f'Invalid Racket byte counts for {name}')
        row['native']['allocated_bytes'] = native
        if 'hoot' not in row:
            continue
        instrument_hoot(name + '.hoot.wasm', 'hoot.probe.wasm', 'main')
        probes = [s['counts'] for s in hoot_run(hoot, case, True)['samples']]
        if not probes[1] or any(x != probes[1] for x in probes[2:]):
            raise ValueError(f'Unstable or missing Hoot counters for {name}')
        row['hoot']['objects'] = sum(probes[1].values())



# compare : Path, Path, Path -> None
#   Rotate engine and workload order. Time each engine in its own fresh process.
def compare(racket, hoot, output):
    config = json.loads(Path('inputs.json').read_text())
    cases = config['cases']
    runtime, = Path.cwd().glob('webracket-runtime-*.wasm')
    excluded = set(config.get('hoot_excluded', []))
    helpers = []
    config['hoot'] = {c['name']: [] for c in cases}
    if any(c['name'] not in excluded for c in cases):
        helpers = [hoot / 'reflect-wasm' / (x + '.wasm') for x in ('wtf8', 'reflect')]
        for line in Path('hoot-builds.txt').read_text().splitlines():
            name, ms = line.split()
            config['hoot'][name].append(float(ms))
    rows = {}
    for case in cases:
        name = case['name']
        rows[name] = dict(iterations=case['iterations'], language=case['language'],
                          numeric=case['numeric'], contrast=case['contrast'], classic=case['classic'],
                          shootout=case['shootout'], representations=case['representations'],
                          numbers_io=case.get('numbers_io', False),
                          reader_search=case.get('reader_search', False),
                          racket=case.get('racket', False),
                          racket2=case.get('racket2', False),
                          racket3=case.get('racket3', False))
        for engine, suffix in zip(ENGINES, ('.wasm', '.hoot.wasm', '.zo')):
            if engine == 'hoot' and name in excluded:
                continue
            builds = config[engine][name]
            if len(builds) != 3 or not all(math.isfinite(x) and x > 0 for x in builds):
                raise ValueError(f'Invalid build samples for {name} on {engine}')
            rows[name][engine] = dict(build_ms=builds, bytes=Path(name + suffix).stat().st_size,
                                      batches_ms=[])
        provider = provider_for(case)
        if provider:
            rows[name]['web']['provider'] = provider.name
            rows[name]['web']['provider_bytes'] = provider.stat().st_size
    for i in range(3):
        for j in range(len(cases)):
            index = (j + i) % len(cases)
            case = cases[index]
            row = rows[case['name']]
            offset = (index + i) % 3
            for engine in ENGINES[offset:] + ENGINES[:offset]:
                if engine not in row:
                    continue
                if engine == 'native':
                    times = native_run(racket, case)
                else:
                    if engine == 'web':
                        data = execute(case)
                        compilation = data['compileMs']
                    else:
                        data = hoot_run(hoot, case)
                        compilation = [m['ms'] for m in data['modules']]
                        sizes = [m['bytes'] for m in data['modules']]
                        if sorted(sizes) != sorted([row['hoot']['bytes']] + [p.stat().st_size for p in helpers]):
                            raise ValueError(f'Unexpected Hoot modules for {case["name"]}')
                    row[engine].setdefault('v8_ms', []).append(sum(compilation))
                    times = [s['ms'] for s in data['samples']]
                if len(times) != case['batches'] or not all(math.isfinite(t) and t > 0 for t in times):
                    raise ValueError(f'Invalid timings for {case["name"]} on {engine}')
                row[engine]['batches_ms'].append(times)
        print(f'Timing round {i+1} checked', flush=True)
    allocations(cases, rows, runtime, hoot, racket)
    report = dict(racket=config['racket'], vm=config['vm'], platform=platform.platform(),
                  node=subprocess.check_output(['node', '-v'], text=True).strip(),
                  date=date.today().isoformat(), web_runtime_bytes=runtime.stat().st_size,
                  hoot_excluded=sorted(excluded), cases=rows)
    if helpers:
        report.update(hoot_runtime=hoot.name, guile=Path('guile-version.txt').read_text(),
                      hoot_runtime_bytes=sum(p.stat().st_size for p in helpers))
    (output / 'samples.json').write_text(json.dumps(report, indent=2) + '\n')
    summarize(report, output)


# summary_row : str, dict -> dict
#   Compare early, cumulative and sustained times and three warm builds.
def summary_row(name, case):
    row = dict(name=name, iterations=case['iterations'])
    for key in ENGINES:
        if key == 'hoot' and key not in case:
            continue
        item = case[key]
        batches = item['batches_ms']
        row[key + '_ms'] = median(v for batch in batches for v in batch[2:5])
        row[key + '_first5_ms'] = median(sum(batch[:5]) for batch in batches)
        row[key + '_sustained_ms'] = median(v for batch in batches for v in batch[24:36])
        row[key + '_build_ms'] = median(item['build_ms'])
        row[key + '_bytes'] = item['bytes']
        if key == 'native':
            row['native_allocated_bytes'] = median(item['allocated_bytes'][2:5])
        else:
            row[key + '_v8_ms'] = median(item['v8_ms'])
            row[key + '_objects'] = item['objects']
    for metric in ('closures', 'args'):
        if metric in case['web']:
            row['web_' + metric] = case['web'][metric]
    return row


# metadata : dict -> str
#   Record the selected toolchain alongside the measurements.
def metadata(report):
    vm = 'CS' if report['vm'] == 'chez-scheme' else report['vm']
    return (f"{report['date']} · Racket {vm} {report['racket']} · Hoot {report['hoot_runtime']} "
            f"· Guile {report['guile']} · Node {report['node']} · {report['platform']}")


# groups_for : list, dict -> dict
#   Compare the two cohorts from the same run and isolate the two large outliers.
def groups_for(rows, cases):
    groups = {}
    # Keep historical selections grouped by their last addition.
    cohorts = ('racket3', 'racket2', 'racket', 'reader_search', 'numbers_io', 'representations',
               'shootout', 'classic', 'contrast', 'numeric')
    cohort = next((key for key in cohorts
                   if any(c.get(key) for c in cases.values())), 'language')
    new = [r for r in rows if cases[r['name']].get(cohort)]
    if new and len(new) < len(rows):
        groups['Previous'] = [r for r in rows if not cases[r['name']].get(cohort)]
        groups['New'] = new
    for name in ('lattice2', 'parsing'):
        if name in cases and len(rows) > 1:
            groups['Without ' + name] = [r for r in rows if r['name'] != name]
    groups['Total'] = rows
    return groups


# add_comparisons : dict, list, dict -> None
#   Distinguish ratios of totals from equally weighted execution speedups.
def add_comparisons(r, members, report):
    r['workloads'] = len(members)
    for engine in ('web', 'hoot'):
        for suffix in ('', '_first5', '_sustained', '_build'):
            key = suffix + '_ms'
            r[engine + '_vs_native' + suffix + '_pct'] = 100 * (r[engine + key] / r['native' + key] - 1)
        support = report[engine + '_runtime_bytes']
        main = r[engine + '_bytes']
        r[engine + '_standalone_bytes'] = main + support * len(members)
        r[engine + '_shared_bytes'] = main + support
    # A standalone deployment needs each program's provider. A shared
    # deployment only needs one copy of each distinct provider.
    web = [report['cases'][item['name']]['web'] for item in members]
    r['web_standalone_bytes'] += sum(item.get('provider_bytes', 0) for item in web)
    r['web_shared_bytes'] += sum({item['provider']: item['provider_bytes']
                                  for item in web if 'provider' in item}.values())
    r['web_vs_hoot_pct'] = 100 * (r['web_ms'] / r['hoot_ms'] - 1)
    for metric in ('first5_ms', 'sustained_ms', 'build_ms', 'v8_ms', 'bytes', 'standalone_bytes', 'shared_bytes', 'objects'):
        baseline = r['hoot_' + metric]
        r['web_vs_hoot_' + metric + '_pct'] = (
            100 * (r['web_' + metric] / baseline - 1) if baseline else None)
    for ref in ('hoot', 'native'):
        r['web_vs_' + ref + '_geomean'] = geometric_mean(x[ref + '_ms'] / x['web_ms'] for x in members)
        r['web_vs_' + ref + '_wins'] = sum(x['web_ms'] < x[ref + '_ms'] for x in members)


# allocation_row : dict -> str
#   Leave a percentage undefined when Hoot allocated no objects.
def allocation_row(r):
    pct = r['web_vs_hoot_objects_pct']
    diff = '—' if pct is None else f'{pct:+.2f}%'
    closures = format(r['web_closures'], ',') if 'web_closures' in r else '—'
    args = format(r['web_args'], ',') if 'web_args' in r else '—'
    return (f"| {r['name']} | {r['web_objects']:,} | {r['hoot_objects']:,} | {diff} | "
            f"{closures} | {args} | {r['native_allocated_bytes']:,} |")


# group_tables : list -> list
#   Report comparable quantities together and keep native byte estimates separate.
def group_tables(totals):
    lines = ['## Group comparisons', '',
             'Each group uses the same run. Totals sum the unrounded medians. '
             'Geometric means give each workload equal weight and divide the reference time by '
             'WebRacket time. A value above 1× favors WebRacket. Percentage changes use the '
             'named reference as denominator. Negative changes mean less time, fewer bytes or fewer objects.', '',
             '| Group | Count | WebRacket ms | Hoot ms | Racket ms | vs Hoot | vs Racket | '
             'Geomean vs Hoot | Geomean vs Racket | Wins vs Hoot | Wins vs Racket |',
             '|---|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|']
    for r in totals:
        lines.append(f"| {r['name']} | {r['workloads']} | {r['web_ms']:,.3f} | {r['hoot_ms']:,.3f} | "
                     f"{r['native_ms']:,.3f} | {r['web_vs_hoot_pct']:+.2f}% | {r['web_vs_native_pct']:+.2f}% | "
                     f"{r['web_vs_hoot_geomean']:.3f}× | {r['web_vs_native_geomean']:.3f}× | "
                     f"{r['web_vs_hoot_wins']} | {r['web_vs_native_wins']} |")
    lines += ['', 'Source compilation uses loaded compilers. V8 compilation measures each program '
              'with its dependencies in a fresh process.', '',
              '| Group | WebRacket build ms | Hoot build ms | Racket build ms | vs Hoot | vs Racket | '
              'WebRacket V8 ms | Hoot V8 ms | vs Hoot |',
              '|---|---:|---:|---:|---:|---:|---:|---:|---:|']
    for r in totals:
        lines.append(f"| {r['name']} | {r['web_build_ms']:,.3f} | {r['hoot_build_ms']:,.3f} | "
                     f"{r['native_build_ms']:,.3f} | {r['web_vs_hoot_build_ms_pct']:+.2f}% | "
                     f"{r['web_vs_native_build_pct']:+.2f}% | {r['web_v8_ms']:,.3f} | "
                     f"{r['hoot_v8_ms']:,.3f} | {r['web_vs_hoot_v8_ms_pct']:+.2f}% |")
    lines += ['', 'All sizes are in bytes. Shared Wasm includes each support module once per group. '
              'Standalone Wasm includes one copy per program.', '',
              '| Group | WebRacket main | Hoot main | vs Hoot | WebRacket shared | Hoot shared | vs Hoot | '
              'WebRacket standalone | Hoot standalone | vs Hoot | Racket .zo |',
              '|---|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|']
    for r in totals:
        sizes = ' | '.join(f"{r['web_' + key]:,} | {r['hoot_' + key]:,} | {r['web_vs_hoot_' + key + '_pct']:+.2f}%"
                           for key in ('bytes', 'shared_bytes', 'standalone_bytes'))
        lines.append(f"| {r['name']} | {sizes} | {r['native_bytes']:,} |")
    lines += ['', 'Allocation counts cover one steady batch per workload.', '',
              '| Group | WebRacket objects | Hoot objects | vs Hoot | WebRacket closures | WebRacket $Args | '
              'Racket estimated bytes |', '|---|---:|---:|---:|---:|---:|---:|']
    lines.extend(allocation_row(r) for r in totals)
    return lines


# write_hoot_comparison : dict, list, dict, Path -> None
#   Build a portable two-engine report from the same unrounded measurements.
def write_hoot_comparison(report, measurements, groups, output):
    fields = ('ms', 'first5_ms', 'sustained_ms', 'build_ms', 'v8_ms', 'bytes', 'standalone_bytes', 'objects')
    rows = []
    for source in measurements:
        row = dict(name=source['name'], iterations=source['iterations'])
        for key in ('web', 'hoot'):
            row[key] = {field: source[key + '_' + field] for field in fields}
        rows.append(row)
    data = dict(rows=rows, groups={k: [r['name'] for r in v] for k, v in groups.items()},
                date=report['date'], hoot=report['hoot_runtime'], node=report['node'])
    template = (HERE / 'comparison-hoot.html').read_text()
    payload = json.dumps(data).replace('<', r'\u003c')
    (output / 'web-vs-hoot.html').write_text(template.replace('/*DATA*/null', payload))


# write_partial : list, Path -> str
#   Publish valid two-engine measurements outside the shared denominators.
def write_partial(extra, output):
    names = ', '.join(r['name'] for r in extra)
    note = f'Hoot lacks native flvectors, so shared totals exclude {names}.'
    with (output / 'without-hoot.csv').open('w', newline='') as port:
        writer = csv.DictWriter(port, fieldnames=extra[0], lineterminator='\n')
        writer.writeheader()
        writer.writerows(extra)
    return note


# summarize : dict, Path -> None
#   Aggregate raw metrics before deriving percentages or adding shared runtime sizes.
def summarize(report, output):
    excluded = set(report.get('hoot_excluded', []))
    common = {k: v for k, v in report['cases'].items() if k not in excluded}
    extra = [summary_row(k, v) for k, v in report['cases'].items() if k in excluded]
    if extra:
        note = write_partial(extra, output)
        if not common:
            (output / 'comparison.csv').write_bytes((output / 'without-hoot.csv').read_bytes())
            text = [note, '', '| Program | WebRacket sustained (ms) | Racket sustained (ms) |',
                    '|---|---:|---:|']
            text.extend(f"| {r['name']} | {r['web_sustained_ms']:.4f} | {r['native_sustained_ms']:.4f} |"
                        for r in extra)
            (output / 'results.md').write_text('\n'.join(text) + '\n')
            page = ('<!doctype html><meta charset="utf-8"><title>Flvector results</title>'
                    '<style>body{font:1rem system-ui;margin:3vw}td,th{padding:.6em;text-align:right}</style>')
            table = '<table><tr><th>Program</th><th>WebRacket (ms)</th><th>Racket (ms)</th></tr>'
            for r in extra:
                table += (f"<tr><td>{escape(r['name'])}</td><td>{r['web_sustained_ms']:.4f}</td>"
                          f"<td>{r['native_sustained_ms']:.4f}</td></tr>")
            (output / 'index.html').write_text(page + '<h1>Sustained execution</h1>' + escape(note)
                                               + table + '</table><a href="comparison.csv">All metrics</a>')
            (output / 'web-vs-hoot.html').write_text(page + escape(note))
            return
    rows = [summary_row(k, v) for k, v in common.items()]
    groups = groups_for(rows, common)
    totals = []
    metrics = [k for k in rows[0] if k not in ('name', 'iterations')]
    for label, members in groups.items():
        group = dict(name=label, iterations='')
        for key in metrics:
            group[key] = sum(r[key] for r in members)
        add_comparisons(group, members, report)
        totals.append(group)
    total = totals[-1]
    for r in rows:
        add_comparisons(r, [r], report)
    with (output / 'comparison.csv').open('w', newline='') as port:
        writer = csv.DictWriter(port, fieldnames=rows[0].keys(), lineterminator='\n')
        writer.writeheader()
        writer.writerows(rows + totals)

    title = f"# WebRacket, Hoot and native Racket on {len(rows)} closure benchmark"
    lines = [title + ('s' if len(rows) != 1 else ''), '',
             metadata(report), '', *group_tables(totals), '', '## Execution time per batch', '',
             'Times are milliseconds. A negative change means faster execution.', '',
             '| Benchmark | Iterations | WebRacket | Hoot | Racket | WebRacket vs Hoot | WebRacket vs Racket | Hoot vs Racket |',
             '|---|---:|---:|---:|---:|---:|---:|---:|']
    for r in rows + [total]:
        lines.append(f"| {r['name']} | {r['iterations']} | {r['web_ms']:,.3f} | {r['hoot_ms']:,.3f} | "
                     f"{r['native_ms']:,.3f} | {r['web_vs_hoot_pct']:+,.2f}% | "
                     f"{r['web_vs_native_pct']:+,.2f}% | {r['hoot_vs_native_pct']:+,.2f}% |")
    for key, title in [('first5_ms', 'First five batches'), ('sustained_ms', 'Sustained execution')]:
        lines += ['', '## ' + title + ' (ms)', '',
                  '| Benchmark | WebRacket | Hoot | Racket | vs Hoot | vs Racket |',
                  '|---|---:|---:|---:|---:|---:|']
        for r in rows + totals:
            w, h, n = (r[engine + '_' + key] for engine in ENGINES)
            lines.append(f"| {r['name']} | {w:,.3f} | {h:,.3f} | {n:,.3f} | "
                         f"{100 * (w/h-1):+.2f}% | {100 * (w/n-1):+.2f}% |")
    print('\n'.join(lines))
    lines += ['', '## Compilation and main program size', '',
              '| Benchmark | WebRacket ms | Hoot ms | Racket ms | vs Hoot | WebRacket Wasm B | Hoot Wasm B | vs Hoot | Racket .zo B |',
              '|---|---:|---:|---:|---:|---:|---:|---:|---:|']
    for r in rows + [total]:
        lines.append(f"| {r['name']} | {r['web_build_ms']:,.3f} | {r['hoot_build_ms']:,.3f} | "
                     f"{r['native_build_ms']:,.3f} | {r['web_vs_hoot_build_ms_pct']:+.2f}% | "
                     f"{r['web_bytes']:,} | {r['hoot_bytes']:,} | {r['web_vs_hoot_bytes_pct']:+.2f}% | {r['native_bytes']:,} |")
    lines += ['', '## Allocations per batch', '',
              '| Benchmark | WebRacket objects | Hoot objects | vs Hoot | WebRacket closures | WebRacket $Args | '
              'Racket estimated bytes |', '|---|---:|---:|---:|---:|---:|---:|']
    lines.extend(allocation_row(r) for r in rows + [total])
    lines += ['', '## Method', '',
              'Each engine ran the same Scheme kernels and iteration counts in three fresh processes. '
              'Process order rotated across rounds. All 36 batch results per process were checked against '
              'native Racket. Early and sustained times pool batches 3–5 and 25–36 respectively. The first-five time is the median of three sums. Setup, startup, '
              'Wasm compilation by V8 and output formatting are outside the execution interval.', '',
              'Compilation uses three warm builds. WebRacket shares a cached split runtime, Hoot compiles '
              'whole programs, and native Racket compiles racket/base modules to .zo files. Sizes exclude '
              'installed engines and JS loaders. Native .zo files depend on the installed Racket runtime.', '',
              'Separate probes count Wasm GC array and struct constructions, including support modules '
              'and excluding the WebRacket opening clock box. Counts use steady batches after lazy metadata '
              'and symbol initialization. Racket uses the median of batches 3–5 for the '
              "deltas from (current-memory-use 'cumulative). The byte estimates include measurement "
              'overhead. They cannot be compared directly to object counts.']
    if extra:
        lines[2:2] = [note + ' See [WebRacket and Racket results](without-hoot.csv).', '']
    (output / 'results.md').write_text('\n'.join(lines) + '\n')
    template = (HERE / 'comparison.html').read_text()
    names = {label: [r['name'] for r in members] for label, members in groups.items()}
    payload = json.dumps(dict(rows=rows, groups=names, meta=metadata(report))).replace('<', r'\u003c')
    (output / 'index.html').write_text(template.replace('/*DATA*/null', payload))
    write_hoot_comparison(report, rows, groups, output)
    if extra:
        link = '<p>' + escape(note) + ' <a href="without-hoot.csv">WebRacket and Racket results</a></p>'
        for file in ('index.html', 'web-vs-hoot.html'):
            path = output / file
            path.write_text(path.read_text().replace('<main>', '<main>' + link, 1))


if __name__ == '__main__':
    compare(*(Path(x) for x in sys.argv[1:]))
