"""Measure the 36-batch variants of the four-way suite."""
from pathlib import Path
import collections,json,os,subprocess,sys,math,statistics,platform,time
t=Path(__file__).resolve().parent
r=t.parents[2]
sys.path.insert(0,str(r/'benchmarks/closures'))
import compare
hoot=r/'.local-tools/hoot-0.10.0/share/guile-hoot/0.10.0'
racket=sys.argv[1]
os.chdir(t/'work')
config=json.load(open('inputs.json'))
old=json.load(open(t/'reference.json'))
cases=config['cases'];names=[c['name'] for c in cases]
engines=['web','hoot','native','chez']
assert len(names)==len(old['cases'])==86==len(set(names))
assert config['racket']==old['racket'] and config['vm']==old['vm']
for x,y in zip(cases,old['cases']):
 assert x['batches']==36 and y['batches']==5
 assert {k:v for k,v in x.items() if k not in ('batches','expected')}=={k:v for k,v in y.items() if k not in ('batches','expected')}
assert (t/'work/guile-version.txt').read_text()=='3.0.11'
assert subprocess.getoutput('node -v')=='v26.3.1'
assert subprocess.getoutput('scheme --version')=='10.2.0-pre-release.2'
if not (t/'chez36.log').exists():
 result=subprocess.run(['scheme','--script','../chez.ss',*names],env=dict(os.environ,ONCE='1'),text=True,capture_output=True,check=True)
 assert result.stdout.count('BUILD ')==86, result.stdout[-800:]
 (t/'chez36.log').write_text(result.stdout+result.stderr)
assert all(Path(n+ext).stat().st_size>0 for n in names for ext in ('.so','.wasm','.hoot.wasm','.zo'))
def run(c,k):
 n=c['name']
 if k=='native':
  return compare.native_run(racket,c)
 if k=='chez':
  env={key:v for key,v in os.environ.items() if key!='BENCH_NATIVE_BYTES'}
  log=compare.checked(['scheme','--program',n+'.so'],c,env)
  return [int(l[7:])/1e6 for l in log.splitlines() if l.startswith('SAMPLE ')]
 if k=='web':
  m=compare.execute(c)
 else:
  log=compare.checked(['node',t/'long-hoot.cjs',hoot,n+'.hoot.wasm',hoot/'reflect-wasm'],c)
  line,=[v for v in log.splitlines() if v.startswith('BENCH ')]
  m=json.loads(line[6:])
  assert len(m['modules'])==3
 return [v['ms'] for v in m['samples']]
log=t/'long.jsonl'
done=set()
if log.exists():
 for line in log.read_text().splitlines():
  a=json.loads(line);done.add((a['round'],a['name'],a['engine']))
with log.open('a') as f:
 for i in range(3):
  for j in range(len(cases)):
   idx=(j+i)%len(cases);c=cases[idx];offset=(idx+i)%4
   for k in engines[offset:]+engines[:offset]:
    key=(i,c['name'],k)
    if key in done:continue
    xs=run(c,k)
    assert len(xs)==36 and all(math.isfinite(x) and x>0 for x in xs),(c['name'],k,xs)
    f.write(json.dumps(dict(round=i,name=c['name'],engine=k,ms=xs))+'\n');f.flush()
    done.add(key)
    if k=='hoot' and c['name']=='lattice2':
     print('Hoot lattice2',i+1,statistics.median(xs[2:5]),statistics.median(xs[24:]),flush=True)
   if (j+1)%10==0:print('round',i+1,j+1,flush=True)
  print('round',i+1,'done',flush=True)
assert len(done)==1032
print('verified',36*len(done),'answers',flush=True)
