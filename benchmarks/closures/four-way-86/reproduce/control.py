"""Small Hoot-only comparison of V8 compilation modes, separate from the main results."""
from pathlib import Path
import sys,os,subprocess,json,statistics,collections
from statistics import median
t=Path(__file__).parent.resolve()
os.chdir(t/'work')
hoot=t.parents[2]/'.local-tools/hoot-0.10.0/share/guile-hoot/0.10.0'
cases={c['name']:c for c in json.load(open('inputs.json'))['cases']}
modes={'default':[],'baseline':['--liftoff-only'],'optimizing':['--no-liftoff']}
names=sys.argv[1:]
assert names
rows=collections.defaultdict(list)
with (t/'control.jsonl').open('w') as f:
 for i in range(3):
  for j,n in enumerate(names):
   for h in range(3):
    mode=list(modes)[(h+j+i)%3]
    cmd=['node',*modes[mode],t/'long-hoot.cjs',hoot,n+'.hoot.wasm',hoot/'reflect-wasm']
    p=subprocess.run(cmd,capture_output=True,text=True,timeout=240)
    assert p.returncode==0 and p.stdout.strip()==cases[n]['expected'],p.stderr[:500]
    line,=[v for v in p.stderr.splitlines() if v.startswith('BENCH ')]
    xs=[v['ms'] for v in json.loads(line[6:])['samples']]
    assert len(xs)==36 and min(xs)>0
    rows[n,mode].append(xs)
    f.write(json.dumps({'name':n,'round':i,'mode':mode,'ms':xs})+'\n');f.flush()
for n in names:
 for mode in modes:
  a,b=[median(v for xs in rows[n,mode] for v in xs[i:j]) for i,j in [(2,5),(24,36)]]
  print(n,mode,round(a,4),round(b,4),round(100*(b/a-1),2))
