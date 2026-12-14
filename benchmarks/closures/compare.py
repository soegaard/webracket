"""Measure and verify a common batch on WebRacket, Hoot and native Racket."""

import csv
from datetime import date
import json
import math
import os
from pathlib import Path
import platform
import re
from statistics import median
import subprocess
import sys

from measure import execute, profile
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
        row['web']['objects'] = sum(v for k, v in counts.items() if '.alloc.' in k) - 1
        instrument_hoot(name + '.hoot.wasm', 'hoot.probe.wasm', 'main')
        probes = [s['counts'] for s in hoot_run(hoot, case, True)['samples']]
        if not probes[1] or any(x != probes[1] for x in probes[2:]):
            raise ValueError(f'Unstable or missing Hoot counters for {name}')
        row['hoot']['objects'] = sum(probes[1].values())
        native = native_run(racket, case, True)
        if len(native) != 5 or min(native) < 0:
            raise ValueError(f'Invalid Racket byte counts for {name}')
        row['native']['allocated_bytes'] = native


# compare : Path, Path, Path -> None
#   Rotate engine and workload order. Time each engine in its own fresh process.
def compare(racket, hoot, output):
    config = json.loads(Path('inputs.json').read_text())
    cases = config['cases']
    runtime, = Path.cwd().glob('webracket-runtime-*.wasm')
    helpers = [hoot / 'reflect-wasm' / (x + '.wasm') for x in ('wtf8', 'reflect')]
    config['hoot'] = {c['name']: [] for c in cases}
    for line in Path('hoot-builds.txt').read_text().splitlines():
        name, ms = line.split()
        config['hoot'][name].append(float(ms))
    rows = {}
    for case in cases:
        name = case['name']
        rows[name] = dict(iterations=case['iterations'])
        for engine, suffix in zip(ENGINES, ('.wasm', '.hoot.wasm', '.zo')):
            builds = config[engine][name]
            if len(builds) != 3 or not all(math.isfinite(x) and x > 0 for x in builds):
                raise ValueError(f'Invalid build samples for {name} on {engine}')
            rows[name][engine] = dict(build_ms=builds, bytes=Path(name + suffix).stat().st_size,
                                      batches_ms=[])
    for i in range(3):
        for j in range(len(cases)):
            index = (j + i) % len(cases)
            case = cases[index]
            row = rows[case['name']]
            offset = (index + i) % 3
            for engine in ENGINES[offset:] + ENGINES[:offset]:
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
                if len(times) != 5 or not all(math.isfinite(t) and t > 0 for t in times):
                    raise ValueError(f'Invalid timings for {case["name"]} on {engine}')
                row[engine]['batches_ms'].append(times)
        print(f'Timing round {i+1} checked', flush=True)
    allocations(cases, rows, runtime, hoot, racket)
    report = dict(racket=config['racket'], vm=config['vm'], platform=platform.platform(),
                  node=subprocess.check_output(['node', '-v'], text=True).strip(),
                  hoot_runtime=hoot.name, guile=Path('guile-version.txt').read_text(),
                  date=date.today().isoformat(), web_runtime_bytes=runtime.stat().st_size,
                  hoot_runtime_bytes=sum(p.stat().st_size for p in helpers), cases=rows)
    (output / 'samples.json').write_text(json.dumps(report, indent=2) + '\n')
    summarize(report, output)


# summary_row : str, dict -> dict
#   Compare the medians of nine warm batches and three loaded compiler runs.
def summary_row(name, case):
    row = dict(name=name, iterations=case['iterations'])
    for key in ENGINES:
        item = case[key]
        row[key + '_ms'] = median(v for batch in item['batches_ms'] for v in batch[2:])
        row[key + '_build_ms'] = median(item['build_ms'])
        row[key + '_bytes'] = item['bytes']
        if key == 'native':
            row['native_allocated_bytes'] = median(item['allocated_bytes'][2:])
        else:
            row[key + '_v8_ms'] = median(item['v8_ms'])
            row[key + '_objects'] = item['objects']
    return row


# metadata : dict -> str
#   Record the selected toolchain alongside the measurements.
def metadata(report):
    vm = 'CS' if report['vm'] == 'chez-scheme' else report['vm']
    return (f"{report['date']} · Racket {vm} {report['racket']} · Hoot {report['hoot_runtime']} "
            f"· Guile {report['guile']} · Node {report['node']} · {report['platform']}")


# summarize : dict, Path -> None
#   Sum unrounded medians. Use native Racket as the timing reference.
def summarize(report, output):
    rows = [summary_row(k, v) for k, v in report['cases'].items()]
    total = dict(name='Total', iterations='')
    for key in list(rows[0])[2:]:
        total[key] = sum(r[key] for r in rows)
    # A standalone deployment includes the support modules for each program.
    # With a shared cache, the whole suite needs just one copy per engine.
    for r in rows + [total]:
        for engine in ('web', 'hoot'):
            r[engine + '_vs_native_pct'] = 100 * (r[engine + '_ms'] / r['native_ms'] - 1)
            support = report[engine + '_runtime_bytes']
            main = r[engine + '_bytes']
            r[engine + '_standalone_bytes'] = main + support * (len(rows) if r is total else 1)
            r[engine + '_shared_bytes'] = main + support
        r['web_vs_hoot_pct'] = 100 * (r['web_ms'] / r['hoot_ms'] - 1)
        for metric in ('build_ms', 'v8_ms', 'bytes', 'standalone_bytes', 'shared_bytes', 'objects'):
            baseline = r['hoot_' + metric]
            r['web_vs_hoot_' + metric + '_pct'] = (
                100 * (r['web_' + metric] / baseline - 1) if baseline else None)
    with (output / 'comparison.csv').open('w', newline='') as port:
        writer = csv.DictWriter(port, fieldnames=rows[0].keys())
        writer.writeheader()
        writer.writerows(rows + [total])

    lines = [f"# WebRacket, Hoot and native Racket on {len(rows)} closure benchmarks", '',
             metadata(report), '', '## Execution time per batch', '',
             'Times are milliseconds. Percentage changes compare elapsed times with native Racket. '
             'A negative change means faster execution. The total sums the per-workload medians.', '',
             '| Benchmark | Iterations | WebRacket | Hoot | Racket | WebRacket vs Racket | Hoot vs Racket |',
             '|---|---:|---:|---:|---:|---:|---:|']
    for r in rows + [total]:
        lines.append(f"| {r['name']} | {r['iterations']} | {r['web_ms']:,.3f} | {r['hoot_ms']:,.3f} | "
                     f"{r['native_ms']:,.3f} | {r['web_vs_native_pct']:+,.2f}% | {r['hoot_vs_native_pct']:+,.2f}% |")
    print('\n'.join(lines))
    lines += ['', '## Totals', '', '| Metric | WebRacket | Hoot | Racket |', '|---|---:|---:|---:|']
    for label, suffix, fmt in [('Execution, ms', '_ms', ',.3f'), ('Compilation, ms', '_build_ms', ',.3f'),
                               ('Main program, bytes', '_bytes', ',')]:
        lines.append(f'| {label} | ' + ' | '.join(format(total[k + suffix], fmt) for k in ENGINES) + ' |')
    web = total['web_shared_bytes']
    hoot = total['hoot_shared_bytes']
    lines += [f"| Wasm with shared modules counted once, bytes | {web:,} | {hoot:,} | — |",
              f"| Wasm GC objects | {total['web_objects']:,} | {total['hoot_objects']:,} | — |",
              f"| Estimated native allocation, bytes | — | — | {total['native_allocated_bytes']:,} |",
              '', '## Compilation and output size', '',
              '| Benchmark | WebRacket ms | Hoot ms | Racket ms | WebRacket Wasm B | Hoot Wasm B | Racket .zo B |',
              '|---|---:|---:|---:|---:|---:|---:|']
    for r in rows + [total]:
        lines.append(f"| {r['name']} | {r['web_build_ms']:,.3f} | {r['hoot_build_ms']:,.3f} | "
                     f"{r['native_build_ms']:,.3f} | {r['web_bytes']:,} | {r['hoot_bytes']:,} | {r['native_bytes']:,} |")
    lines += ['', '## Allocations per batch', '',
              '| Benchmark | WebRacket objects | Hoot objects | Racket estimated bytes |', '|---|---:|---:|---:|']
    for r in rows + [total]:
        lines.append(f"| {r['name']} | {r['web_objects']:,} | {r['hoot_objects']:,} | {r['native_allocated_bytes']:,} |")
    lines += ['', '## Method', '',
              'Each engine ran the same Scheme kernels and iteration counts in three fresh processes. '
              'Process order rotated across rounds. All five batch results per process were checked against '
              'native Racket. Times use the median of batches 3–5 pooled across processes. Setup, startup, '
              'Wasm compilation by V8 and output formatting are outside the execution interval.', '',
              'Compilation uses three warm builds. WebRacket shares a cached split runtime, Hoot compiles '
              'whole programs, and native Racket compiles racket/base modules to .zo files. Sizes exclude '
              'installed engines and JS loaders. Native .zo files depend on the installed Racket runtime.', '',
              'Separate probes count Wasm GC array and struct constructions, including support modules '
              'and excluding the WebRacket opening clock box. Racket uses the median of the final three '
              "deltas from (current-memory-use 'cumulative). The byte estimates include measurement "
              'overhead. They cannot be compared directly to object counts.']
    (output / 'results.md').write_text('\n'.join(lines) + '\n')
    template = (HERE / 'comparison.html').read_text()
    payload = json.dumps(dict(rows=rows, meta=metadata(report))).replace('<', r'\u003c')
    (output / 'index.html').write_text(template.replace('/*DATA*/null', payload))


if __name__ == '__main__':
    compare(*(Path(x) for x in sys.argv[1:]))
