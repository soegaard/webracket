"""Compare Bigloo, Chez and optionally Gambit with a matching compare.rkt run."""
import argparse
import csv
import json
import math
import os
from pathlib import Path
import re
import signal
from statistics import median
import subprocess
import time

HERE = Path(__file__).resolve().parent
HOSTS = ('web', 'hoot', 'bigloo', 'native', 'chez')


def save(path, data):
    temporary = path.with_suffix('.tmp')
    temporary.write_text(json.dumps(data, allow_nan=False))
    temporary.replace(path)


def command(args, timeout=180, **opts):
    # Bigloo launches an assembler and its shell launcher starts Node.
    # Limit the whole process group when any child exceeds the timeout.
    with subprocess.Popen(args, stdout=subprocess.PIPE, stderr=subprocess.PIPE,
                          start_new_session=True, **opts) as process:
        try:
            stdout, stderr = process.communicate(timeout=timeout)
        except subprocess.TimeoutExpired:
            os.killpg(process.pid, signal.SIGKILL)
            process.communicate()
            raise ValueError(f'Timed out after {timeout} seconds')
        if process.returncode:
            raise ValueError((stderr or stdout).decode(errors='replace')[:2400]
                             or f'Process exited with {process.returncode}')
        return stdout.decode(), stderr.decode()


def build(names):
    result = dict(chez={}, bigloo={}, errors={}, versions={})
    result['versions']['bigloo'] = subprocess.getoutput('bigloo -version').strip()
    result['versions']['chez'] = subprocess.getoutput('scheme --version').strip()
    result['versions']['revision'] = subprocess.check_output(
        ['git', '-C', HERE, 'rev-parse', '--short=9', 'HEAD'], text=True).strip()
    result['versions']['node'] = subprocess.check_output(['node', '-v'], text=True).strip()
    output, warnings = command(['scheme', '--script', HERE/'compile-chez.ss', *names])
    Path('chez-build.log').write_text(output + warnings)
    for line in output.splitlines():
        if line.startswith('BUILD '):
            _, n, ns = line.split()
            result['chez'].setdefault(n, dict(build_ms=[], bytes=Path(n+'.so').stat().st_size))['build_ms'].append(int(ns)/1e6)
        elif line.startswith('FAIL '):
            raise ValueError(line)
    if set(names) != set(result['chez']) or any(len(r['build_ms']) != 3 for r in result['chez'].values()):
        raise ValueError('Incomplete Chez build')
    save(Path('builds.json'), result)
    for i in range(3):
        for n in names[i:] + names[:i]:
            if n in result['errors']:
                continue
            start = time.perf_counter()
            try:
                command(['bigloo', '-wasm', '-O3', '-o', n+'.bgl', n+'.bgl.scm'], timeout=45)
                elapsed = 1000*(time.perf_counter()-start)
                size = Path(n+'.bgl.wasm').stat().st_size
                result['bigloo'].setdefault(n, dict(build_ms=[], bytes=size))['build_ms'].append(elapsed)
            except ValueError as exc:
                result['errors'][n] = {'stage':'build', 'detail':str(exc)}
                result['bigloo'].pop(n, None)
                print('Failed build', n, flush=True)
            save(Path('builds.json'), result)
        print('Build round', i+1, len(result['bigloo']), flush=True)


def instrument(path, dest):
    # Count dynamic Wasm GC constructors only. Initializer expressions
    # precede the clock and do not have their own instruction lines.
    wat = subprocess.check_output(['wasm-tools', 'print', path], text=True)
    pattern = r'(?m)^ +(?:array|struct)\.new\w*\b'
    counted, sites = re.subn(pattern, lambda m:
        '    global.get $bench_alloc i64.const 1 i64.add global.set $bench_alloc\n'+m[0], wat)
    if not sites:
        raise ValueError(f'No allocation sites in {path}')
    counted = counted.rstrip()[:-1] + '(global $bench_alloc (export "bench:objects") (mut i64) (i64.const 0)))'
    subprocess.run(['wasm-tools','parse','-o',dest,'-'],input=counted,text=True,check=True)
    subprocess.run(['wasm-tools','validate',dest],check=True)


def measure(case, host, probe=False):
    n = case['name']
    env = os.environ.copy()
    env.pop('BENCH_NATIVE_BYTES', None)
    if host == 'chez':
        if probe:
            env['BENCH_NATIVE_BYTES'] = '1'
        args = ['scheme','--program',n+'.so']
    else:
        env['NODEOPTEXTRA'] = '--require ' + str(HERE/'measure-bigloo.cjs')
        env['BENCH_BIGLOO_PROBE'] = '1' if probe else '0'
        args = ['./'+n+'.bgl']
    stdout, stderr = command(args,env=env)
    answer = stdout.strip()
    if host == 'bigloo' and n == 'pidigits':
        # Bigloo prefixes exact bignums with #z, including decimal digits.
        answer = re.sub(r'(?<=[( ])#z([0-9]+)(?=[ )])', r'\1', answer)
    if answer != case['expected']:
        raise ValueError(f'Answer mismatch: expected {case["expected"][:160]}, received {answer[:160]}')
    if host == 'chez':
        values = [int(x[7:]) for x in stderr.splitlines() if x.startswith('SAMPLE ')]
        if len(values) != 36 or min(values)<0:
            raise ValueError('Invalid Chez samples')
        if probe:
            return dict(allocated_bytes=values)
        return dict(batches_ms=[v/1e6 for v in values])
    line, = [l for l in stderr.splitlines() if l.startswith('BENCH ')]
    data = json.loads(line[6:])
    values = data['counts' if probe else 'stamps']
    if len(values) != 72 or len(data['modules']) != 2:
        raise ValueError('Expected 72 clock calls and two Wasm modules')
    deltas = [end-start for start,end in zip(values[::2],values[1::2])]
    if probe:
        if min(deltas)<0 or len(set(deltas[1:])) != 1:
            raise ValueError(f'Unstable Bigloo counters for {n}')
        return dict(objects=deltas[1], counts=deltas)
    return dict(batches_ms=deltas, v8_ms=sum(m['ms'] for m in data['modules']),
                runtime_bytes=data['modules'][0]['size'], program_bytes=data['modules'][1]['size'])


def collect(cases, probe):
    result = json.loads(Path('builds.json').read_text())
    if any(len(row['build_ms']) != 3 for host in ('bigloo','chez') for row in result[host].values()):
        raise ValueError('Run all build rounds before measuring')
    path = Path('probes.json' if probe else 'times.json')
    if probe and result['bigloo']:
        launcher = Path(next(iter(result['bigloo']))+'.bgl').read_text()
        lib = re.search(r'BIGLOOLIBDIR=\$\{BIGLOOLIBDIR:-([^}]+)\}', launcher)[1]
        runtime = Path(os.getenv('BIGLOOLIBDIR',lib))/'bigloo_s.wasm'
        instrument(runtime, 'runtime.probe.wasm')
        result['runtime_bytes'] = runtime.stat().st_size
    for i in range(1 if probe else 3):
        for j,case in enumerate(cases[i:]+cases[:i]):
            n = case['name']
            for host in (('bigloo','chez') if j%2==0 else ('chez','bigloo')):
                if n not in result[host]:
                    continue
                row = result[host][n]
                if probe and host == 'bigloo':
                    instrument(n+'.bgl.wasm','client.probe.wasm')
                reading = measure(case,host,probe)
                if probe:
                    row.update(reading)
                else:
                    values = reading['batches_ms']
                    if len(values)!=36 or not all(math.isfinite(x) and x>0 for x in values):
                        raise ValueError(f'Bad timing for {n} on {host}')
                    row.setdefault('batches_ms',[]).append(values)
                    if host=='bigloo':
                        if reading['program_bytes'] != row['bytes']:
                            raise ValueError(f'Bigloo program changed for {n}')
                        row.setdefault('v8_ms',[]).append(reading['v8_ms'])
                        row['runtime_bytes'] = reading['runtime_bytes']
            save(path,result)
            if (j+1)%10==0 or j+1==len(cases):
                print(path,i+1,j+1,n,flush=True)


def summarize(row, *, allocation_missing=False, rounds=3):
    batches = row['batches_ms']
    if (rounds not in (3, 4) or len(batches) != rounds or len(row['build_ms']) != rounds or
            any(len(b) != 36 for b in batches) or
            any(not math.isfinite(x) or x <= 0 for b in [*batches,row['build_ms']] for x in b)):
        raise ValueError('Missing or invalid timing samples')
    out = dict(short=median(v for b in batches for v in b[2:5]),
               first5=median(sum(b[:5]) for b in batches),
               sustained=median(v for b in batches for v in b[24:]),
               cumulative=median(sum(b) for b in batches),
               build=median(row['build_ms']), size=row['bytes'])
    if 'v8_ms' in row:
        if len(row['v8_ms']) != rounds:
            raise ValueError('Missing V8 measurements')
        if not all(math.isfinite(x) and x > 0 for x in row['v8_ms']):
            raise ValueError('Invalid V8 compilation time')
        out.update(v8=median(row['v8_ms']), wasm=row['bytes'])
    if allocation_missing:
        return out
    if 'objects' in row:
        out['objects'] = row['objects']
    else:
        if len(row['allocated_bytes']) != 36 or any(v < 0 or not math.isfinite(v) for v in row['allocated_bytes']):
            raise ValueError('Invalid allocated byte samples')
        out.update(allocated=median(row['allocated_bytes'][2:5]))
    return out


# Report the observed failure of this adapter and toolchain, not a language limit.
REASONS = {
    'pnpoly':'Wasm validation failed on ref.eq operands.',
    'puzzle':'Bigloo treats the local loop name try as syntax.',
    'takr2':'The compiler exceeded the 45 second build limit.',
    'mbrot-z':'The complex literal and complex arithmetic primitives were unavailable.',
    'pi':'Missing let-values and integer-sqrt/remainder bindings.',
    'chudnovsky':'Missing define-values and integer-sqrt/remainder bindings.',
    'meteor':'The reader rejected the #:when keyword in the iteration clauses.',
    'binarytrees-struct':'The preamble lacks inherited Racket structure declarations.',
    'mandelbrot-generic':'The local macro for repeated let bindings failed to expand.',
}


def merge(cases, main, times, probes):
    names = {c['name'] for c in cases}
    if set(main['cases']) != names or set(times['chez']) != names:
        raise ValueError('The comparison cohorts differ')
    if times['versions'] != probes['versions'] or main['node'] != times['versions']['node']:
        raise ValueError('The compiler or Node versions differ')
    if (set(times['bigloo']) | set(times['errors']) != names or
            set(times['bigloo']) & set(times['errors'])):
        raise ValueError('Incomplete Bigloo coverage')
    missing = {}
    for case in cases:
        n = case['name']
        row = main['cases'][n]
        if case['iterations'] != row['iterations'] or case['batches'] != 36:
            raise ValueError(f'Workload mismatch for {n}')
        if 'hoot' not in row:
            missing.setdefault(n,{})['hoot'] = 'Hoot 0.10 lacks native flvectors.'
        for host in ('bigloo','chez'):
            if n not in times[host]:
                reason = REASONS.get(n, 'Build failed. See the compiler diagnostics.')
                missing.setdefault(n,{})[host] = reason
                continue
            r = row[host] = times[host][n]
            probe = probes[host][n]
            if r['bytes'] != probe['bytes'] or r['build_ms'] != probe['build_ms']:
                raise ValueError(f'Build mismatch for {n}')
            if host=='bigloo':
                if len(probe['counts']) != 36 or set(probe['counts'][1:]) != {probe['objects']}:
                    raise ValueError(f'Unstable Bigloo counters for {n}')
                if r['runtime_bytes'] != probes['runtime_bytes']:
                    raise ValueError('Bigloo runtime changed')
                r.update(objects=probe['objects'],counts=probe['counts'])
            else:
                r['allocated_bytes'] = probe['allocated_bytes']
        for host in HOSTS:
            if host in row:
                row[host]['metrics'] = summarize(row[host])
    main.update(versions=times['versions'], revision=times['versions']['revision'], missing=missing,
                bigloo_runtime_bytes=probes.get('runtime_bytes',0))
    return main


def include_gambit(data, cases, generated, receipt):
    """Match the exact answers and inputs before admitting Gambit measurements."""
    if cases != generated or receipt['versions']['node'] != data['node']:
        raise ValueError('Gambit inputs or Node version differ')
    names = {case['name'] for case in cases}
    errors, rows = receipt['errors'], receipt['rows']
    if set(rows) != names or not set(errors) <= names:
        raise ValueError('Incomplete Gambit coverage')
    for case in cases:
        n = case['name']
        row = rows[n]
        if n in errors:
            failure = errors[n]
            reason = failure['detail'].splitlines()[0][:150]
            if failure['stage'] != 'probe':
                data['missing'].setdefault(n,{})['gambit'] = (
                    failure['stage'].capitalize() + ' failed. ' + reason)
                continue
            # A failed counter cannot invalidate the checked timed processes.
            row.pop('allocated_bytes',None)
            data['missing'].setdefault(n,{})['gambit'] = 'Only allocated bytes unavailable. ' + reason
        row['metrics'] = summarize(row, allocation_missing=n in errors)
        data['cases'][n]['gambit'] = row
    data['versions'].update(receipt['versions'])
    data['gambit_runtime_bytes'] = 0  # Statically linked into each standalone binary.
    data['gambit_errors'] = errors


def totals(data, names, hosts):
    # Use the same programs for every selected engine. Shared runtime and
    # provider modules count once when measuring deployed Wasm size.
    shared = [n for n in names if all(h in data['cases'][n] for h in hosts)]
    results = {}
    for h in hosts:
        rows = [data['cases'][n][h] for n in shared]
        if not rows:
            continue
        keys = set.intersection(*(set(r['metrics']) for r in rows))
        sums = {m:sum(r['metrics'][m] for r in rows) for m in rows[0]['metrics'] if m in keys}
        if 'wasm' in sums:
            providers = {r['provider']:r['provider_bytes'] for r in rows if 'provider' in r}
            sums['deployed'] = sums['wasm'] + data[h+'_runtime_bytes'] + sum(providers.values())
        results[h] = sums
    return shared,results


def publish(data, output, archive=None):
    output.mkdir(exist_ok=True,parents=True)
    save(output/'samples.json',data)
    report = (HERE/'five.html').read_text()
    # Keep each run's cases, compatibility gaps and shared runtime costs together.
    def embed(run):
        return json.dumps(run,allow_nan=False,separators=(',',':')).replace('<',r'\u003c')
    (output/'index.html').write_text(report.replace('ARCHIVED_DATA',embed(archive))
                                           .replace('BENCHMARK_DATA',embed(data)))
    names = list(data['cases'])
    six = 'gambit' in data['versions']
    wasm = HOSTS[:3] + (('gambit',) if six else ())
    hosts = wasm + HOSTS[3:]
    groups = {'All six' if six else 'All five':hosts,'Wasm':wasm,
              **({'Wasm GC':HOSTS[:3], 'Allocated bytes':hosts[3:]} if six else {}),
              **{'WebRacket vs '+h:('web',h) for h in hosts[1:]}}
    with (output/'comparison.csv').open('w',newline='') as f:
        writer = csv.writer(f, lineterminator='\n')
        writer.writerow(['Benchmark','Compiler','Metric','Value','Change vs WebRacket (%)','Coverage'])
        def write(label, results, count):
            for h, row in results.items():
                for m, value in row.items():
                    base = results.get('web',{}).get(m)
                    delta = 100*(value/base-1) if base else ''
                    writer.writerow([label,h,m,value,delta,count])
        for n in names:
            write(n,{h:data['cases'][n][h]['metrics'] for h in hosts if h in data['cases'][n]},1)
        for label,group in groups.items():
            eligible = names
            if label == 'Allocated bytes':
                eligible = [n for n in names if all(
                    'allocated' in data['cases'][n].get(h,{}).get('metrics',{}) for h in group)]
            shared,results = totals(data,eligible,group)
            print(label,len(shared),{h:round(r['sustained'],3) for h,r in results.items()})
            write(label,results,len(shared))
    with (output/'coverage.csv').open('w',newline='') as f:
        w=csv.writer(f, lineterminator='\n')
        w.writerow(['Benchmark',*hosts])
        for name in names:
            w.writerow([name,*[data['missing'].get(name,{}).get(h,'Checked') for h in hosts]])


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('stage', choices=['build','time','probe','report'])
    parser.add_argument('work', type=Path)
    parser.add_argument('--three',type=Path,help='samples.json from compare.rkt')
    parser.add_argument('--concurrent',action='store_true',help='note overlap between run groups')
    parser.add_argument('--gambit',type=Path,help='work directory with cases.json and gambit.json')
    parser.add_argument('--archive',type=Path,help='earlier five-way samples.json for a separate report view')
    args=parser.parse_args()
    work=args.work.resolve()
    source=args.three.resolve() if args.three else None
    archive=args.archive.resolve() if args.archive else None
    gambit=args.gambit.resolve() if args.gambit else None
    os.chdir(work)
    cases=json.loads(Path('cases.json').read_text())
    if args.stage=='build':
        build([c['name'] for c in cases])
    elif args.stage=='report':
        if not source:
            parser.error('report requires --three')
        data=merge(cases,json.loads(source.read_text()),json.loads(Path('times.json').read_text()),
                   json.loads(Path('probes.json').read_text()))
        if gambit:
            include_gambit(data,cases,json.loads((gambit/'cases.json').read_text()),
                           json.loads((gambit/'gambit.json').read_text()))
        if args.concurrent:
            data['concurrent'] = True
        output = work.parent / 'results'
        publish(data, output, json.loads(archive.read_text()) if archive else None)
        if gambit:
            from cached_comparison import pin
            pin(data, cases, work, output)
    else:
        collect(cases,args.stage=='probe')


if __name__=='__main__':
    main()
