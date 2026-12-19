"""Combine fresh WebRacket measurements with a pinned six-compiler run."""
import argparse
import hashlib
import json
import os
from pathlib import Path
import re
import subprocess

import five

HERE = Path(__file__).resolve().parent
# WebRacket implementation and presentation changes do not affect reference runs.
ADAPTERS = ('compare.py', 'compare.rkt', 'five.py', 'five.rkt', 'gambit.py',
            'gambit.rkt', 'gambit-driver.scm', 'compile-chez.ss', 'compile-hoot.scm',
            'measure.cjs', 'measure-hoot.cjs', 'measure-bigloo.cjs', 'measure-gambit.js',
            'bigloo-prelude.scm', 'chez-prelude.scm', 'gambit-prelude.scm',
            'hoot-meteor.scm', 'hoot-racket3.scm', 'hoot-racket3-hash.scm',
            'profile_wat.py')


# digest : object -> str
#   Fingerprint the same JSON content independently of formatting.
def digest(value):
    return hashlib.sha256(json.dumps(value, sort_keys=True, allow_nan=False).encode()).hexdigest()


# workload : dict Path -> str
#   Include the generated source, iterations, flags, batch count and expected answers.
def workload(case, work):
    source = (work / (case['name'] + '.rkt')).read_bytes()
    return digest([case, hashlib.sha256(source).hexdigest()])


# adapters : -> dict
#   Pin reference translations, timing drivers and allocation instrumentation.
def adapters():
    return {name: hashlib.sha256((HERE / name).read_bytes()).hexdigest() for name in ADAPTERS}


# cpu : -> str
#   Distinguish machines that report the same platform and architecture.
def cpu():
    command = ['node', '-p', "require('os').cpus()[0].model"]
    return subprocess.check_output(command, text=True).strip()


# pin : dict list Path Path -> None
#   Save a small manifest alongside the original standalone report.
def pin(data, cases, work, output):
    if ('reference' in data or 'gambit' not in data['versions'] or
            set(data['cases']) != {c['name'] for c in cases}):
        raise ValueError('Expected a complete, freshly measured six-compiler report')
    keys = {c['name']: workload(c, work) for c in cases}
    manifest = dict(samples=digest(data), cpu=cpu(), adapters=adapters(), workloads=keys)
    (output / 'cache.json').write_text(json.dumps(manifest, indent=2, sort_keys=True) + '\n')


# combine : dict Path -> dict
#   Replace only the WebRacket arm after checking cohort, host and reference integrity.
def combine(report, reference):
    manifest = json.loads((reference / 'cache.json').read_text())
    html = (reference / 'index.html').read_text()
    match = re.search(r'id="data" type="application/json">(.*?)</script>', html, re.S)
    if not match:
        raise ValueError('Missing reference samples')
    data = json.loads(match[1])
    if manifest['samples'] != digest(data):
        raise ValueError('Reference measurements changed')
    if manifest['adapters'] != adapters():
        raise ValueError('Reference adapter changed')
    if manifest['cpu'] != report['cpu']:
        raise ValueError('CPU changed')
    for key in ('platform', 'node', 'racket'):
        if data[key] != report[key]:
            raise ValueError(f'{key} changed')
    if set(report['cases']) != set(data['cases']):
        raise ValueError('Benchmark set changed')
    for name, result in report['cases'].items():
        case = data['cases'][name]
        if (result['workload'] != manifest['workloads'][name] or
                result['iterations'] != case['iterations']):
            raise ValueError(f'Workload changed for {name}')
        counts = result['counts']
        row = dict(build_ms=result['build_ms'], bytes=result['wasm_bytes'],
                   batches_ms=result['batches_ms'], v8_ms=result['v8_ms'],
                   objects=result['allocations'],
                   closures=sum(x for k,x in counts.items() if '.closure.' in k),
                   args=sum(x for k,x in counts.items() if k.endswith('.Args')))
        if 'provider' in result:
            provider = result['provider']
            row.update(provider=provider, provider_bytes=report['provider_bytes'][provider])
        row['metrics'] = five.summarize(row, rounds=report.get('rounds', 3))
        case['web'] = row
    data['reference'] = dict(date=data['date'], revision=data['revision'],
                             samples=manifest['samples'], cpu=manifest['cpu'])
    data.update(date=report['date'], revision=report['revision'],
                web_runtime_bytes=report['runtime_bytes'])
    return data


# publish : dict Path -> None
#   Write a separate comparison beside the WebRacket receipt, leaving the cache intact.
def publish(report, receipt):
    reference = Path(os.environ.get('CLOSURE_REFERENCE', HERE / 'six-way-104')).resolve()
    data = combine(report, reference)
    dest = receipt.with_name(receipt.stem + '-six-way')
    if dest.resolve() == reference:
        raise ValueError('Cannot overwrite the reference report')
    five.publish(data, dest)
    print('Six-compiler comparison', dest / 'index.html')


if __name__ == '__main__':
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('receipt', type=Path)
    args = parser.parse_args()
    publish(json.loads(args.receipt.read_text()), args.receipt)
