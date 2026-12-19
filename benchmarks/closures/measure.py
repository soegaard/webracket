"""Measure ordinary split modules and verify a separately instrumented copy."""

from datetime import date
import json
import os
from pathlib import Path
import platform
import re
from statistics import median
import subprocess
import sys

import cached_comparison
from profile_wat import instrument


# provider_for : dict -> Path | None
#   Find the provider used by this host even when the directory has stale sidecars.
def provider_for(case):
    host = Path(case['name'] + '.js').read_text()
    match = re.search(r'webracket-providers-[0-9a-f]+\.wasm', host)
    return Path(match[0]) if match else None


# execute : dict, bool -> dict
#   Check every answer, including warmups and intermediate batches.
def execute(case, probe=False):
    env = os.environ.copy()
    env['BENCH_PROBE'] = '1' if probe else ''
    provider = provider_for(case)
    env['BENCH_PROVIDER'] = '1' if provider else ''
    result = subprocess.run(['node', '--require', Path(__file__).with_suffix('.cjs'),
                             case['name'] + '.js'], env=env, capture_output=True,
                            text=True, timeout=180)
    if result.returncode or result.stdout.strip() != case['expected']:
        raise ValueError(f"{case['name']} probe={probe}: expected {case['expected']}, "
                         f"got {result.stdout} {result.stderr[:1200]}")
    line, = [s for s in result.stderr.splitlines() if s.startswith('BENCH ')]
    data = json.loads(line.removeprefix('BENCH '))
    if len(data['compileMs']) != (3 if provider else 2) or len(data['samples']) != case.get('batches', 5):
        raise ValueError(f"Unexpected compilation or clock markers for {case['name']}")
    if any(bool(sample['counts']) != probe for sample in data['samples']):
        raise ValueError('Timing and profiling builds must be separate')
    return data


# profile : dict [dict] -> dict
#   Check steady counts and record lazily created metadata separately.
def profile(case, row=None):
    instrument(Path(case['name'] + '.wat'), 'program.probe.wasm', 'program')
    provider = provider_for(case)
    if provider:
        instrument(provider.with_suffix('.compact.wat'), 'provider.probe.wasm', 'provider')
    samples = execute(case, probe=True)['samples']
    initial = samples[0]['counts']
    counts = samples[1]['counts']
    extra = {k: v - counts[k] for k, v in initial.items() if v != counts[k]}
    # The outer, capture-free exception handler is initialized on first use.
    # Both counters describe the same object. Only accept that exact pair.
    if (case['name'] == 'except' and extra.get('program.alloc.struct.$Closure') == 1
            and extra.get('program.closure.0') == 1):
        del extra['program.alloc.struct.$Closure'], extra['program.closure.0']
        if row is not None:
            row['first_batch_handler_closures'] = 1
    # The first byte display initializes two runtime structure types.
    # Require the entire observed delta, including the duplicate pair counter.
    if case['name'] == 'strcat' and extra == {
            'runtime.alloc.struct.$StructType': 2, 'runtime.alloc.struct.$HashEqMutable': 2,
            'runtime.alloc.array.$Array': 2, 'runtime.alloc.struct.$Pair': 10, 'runtime.Pair': 10}:
        if row is not None:
            row['first_batch_strcat'] = {k: v for k, v in extra.items() if '.alloc.' in k}
        extra = {}
    # The parser and reader intern identifiers on first use and can grow the symbol
    # table. Limit that exception to its initial batch, keeping all later
    # counters (including non-allocation counters) exactly reproducible.
    interning = {'runtime.alloc.struct.$Symbol', 'runtime.alloc.struct.$SymbolTable',
                 'runtime.alloc.array.$Array'} if case['name'] in ('parsing', 'read1') else set()
    if (any(s['counts'] != counts for s in samples[2:]) or
            any(v < 0 or (not k.endswith('.alloc.struct.$ProcedureInfo') and k not in interning)
                for k, v in extra.items())):
        raise ValueError(f"Unstable counters for {case['name']}, first batch differences {extra}")
    if row is not None:
        row['first_batch_metadata'] = sum(v for k, v in extra.items() if k not in interning)
        if interning:
            row['first_batch_interning'] = {k: v for k, v in extra.items() if k in interning}
    if not any((k.startswith('program.direct.') or k == 'program.loop-jump') and n
               for k, n in counts.items()):
        raise ValueError(f"No direct calls or loop jumps observed in {case['name']}")
    return {k: v for k, v in sorted(counts.items()) if v}


# main : Path -> None
#   Preserve the raw timing samples and one shared runtime size in a JSON receipt.
def main(output):
    config = json.loads(Path('inputs.json').read_text())
    cases = config['cases']
    runtime, = Path.cwd().glob('webracket-runtime-*.wasm')
    rows = {}
    core_ms = []
    providers = {}
    for case in cases:
        name = case['name']
        rows[name] = dict(iterations=case['iterations'], build_ms=config['builds'][name],
                          wasm_bytes=Path(name + '.wasm').stat().st_size,
                          workload=cached_comparison.workload(case, Path.cwd()),
                          engine_ms=[], v8_ms=[], batches_ms=[], run_ms=[], cumulative_ms=[], sustained_ms=[])
        provider = provider_for(case)
        if provider:
            providers[provider.name] = provider.stat().st_size
            rows[name]['provider'] = provider.name
            rows[name]['provider_engine_ms'] = []
    for round_no in range(3):
        offset = round_no % len(cases)
        for case in cases[offset:] + cases[:offset]:
            data = execute(case)
            row = rows[case['name']]
            core, *support, program = data['compileMs']
            if support:
                row['provider_engine_ms'].extend(support)
            row['v8_ms'].append(sum(data['compileMs']))
            core_ms.append(core)
            row['engine_ms'].append(program)
            times = [s['ms'] for s in data['samples']]
            if len(times) != 36:
                raise ValueError(f"{case['name']} needs 36 batches for the timing windows")
            row['batches_ms'].append(times)
            row['run_ms'].extend(times[2:5])
            # Keep growth and warmup costs in the process where they occurred.
            row['cumulative_ms'].append(sum(times[:5]))
            row['sustained_ms'].extend(times[24:36])
        print('Timing round', round_no + 1, 'checked', flush=True)

    instrument(runtime.with_suffix('.compact.wat'), 'runtime.probe.wasm', 'runtime')
    print('Workload     Build ms    V8 ms  Short ms  First 5 ms  Sustained ms    Wasm B   Closures       Free        Args       Pairs   All allocs')
    totals = [0] * 11
    for case in cases:
        name = case['name']
        row = rows[name]
        counts = row['counts'] = profile(case, row)
        closures = sum(v for k, v in counts.items() if '.closure.' in k)
        free = sum(v for k, v in counts.items() if k.endswith('.Free'))
        args = sum(v for k, v in counts.items() if k.endswith('.Args'))
        pairs = sum(v for k, v in counts.items() if k.endswith('.Pair'))
        # The opening timestamp is boxed after the first clock import.
        if not counts.get('runtime.alloc.struct.$Flonum'):
            raise ValueError(f'Missing clock allocation for {name}')
        allocations = sum(v for k, v in counts.items() if '.alloc.' in k) - 1
        if allocations < closures + free + args + pairs:
            raise ValueError(f'Incomplete allocation counts for {name}')
        row['allocations'] = allocations
        values = [median(row['build_ms']), median(row['engine_ms']), median(row['run_ms']),
                  median(row['cumulative_ms']), median(row['sustained_ms']), row['wasm_bytes'],
                  closures, free, args, pairs, allocations]
        totals = [a + b for a, b in zip(totals, values)]
        print_row(name, values)

    print_row('Programs', totals)
    print(f'Shared runtime: {runtime.stat().st_size} bytes, {median(core_ms):.3f} ms V8')

    for name, size in providers.items():
        print(f'Shared provider {name}: {size} bytes')
    revision = subprocess.run(['git', 'rev-parse', '--short', 'HEAD'],
                              cwd=Path(__file__).resolve().parent, capture_output=True, text=True)
    report = dict(cpu=cached_comparison.cpu(), date=date.today().isoformat(), revision=revision.stdout.strip() or 'unknown',
                  provider_bytes=providers, racket=config['racket'], node=subprocess.check_output(['node', '-v'], text=True).strip(),
                  platform=platform.platform(), runtime_bytes=runtime.stat().st_size,
                  runtime_engine_ms=core_ms, cases=rows)
    output.write_text(json.dumps(report, indent=2) + '\n')
    if os.environ.get('CLOSURE_CASES', '').strip() == 'all':
        try:
            cached_comparison.publish(report, output)
        except (ValueError, KeyError, OSError, subprocess.CalledProcessError) as error:
            print(f'Skipping cached comparison ({error}). Refresh the six-compiler reference.',
                  file=sys.stderr)


# print_row : str, list -> None
#   Show the same units for a single program and the sum of program medians.
def print_row(name, values):
    build, engine, run, cumulative, sustained, size, closures, free, args, pairs, allocations = values
    print(f"{name:12} {build:8.2f} {engine:8.3f} {run:9.2f} {cumulative:11.2f} {sustained:13.2f} {size:9} "
          f"{closures:10} {free:10} {args:11} {pairs:11} {allocations:12}", flush=True)


if __name__ == '__main__':
    main(Path(sys.argv[1]))
