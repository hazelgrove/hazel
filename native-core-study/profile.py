"""Measure the inclusive Menhir share of one already-built quick run."""
from collections import Counter
from pathlib import Path
import json, os, subprocess, sys

profile = Path(os.environ['TMPDIR'])/'profile'
profile.mkdir(exist_ok=True)
bundle = Path.home()/'.cache/dune/files/v4/ef/ef422526ca9de65e8030c56373ae090e'
if not bundle.exists() or bundle.stat().st_size != 96525064:
    sys.exit('prebuilt December 16 bundle unavailable')
with bundle.open('rb') as f:
    functions = [n for n,s in enumerate(f) if b'function program(menhir_lexer, menhir_lexbuf)' in s]
assert len(functions) == 1
print('program, zero-based line',functions[0],flush=True)
if '--reuse' not in sys.argv:
    for rel in ['hazel-programs','test','src','node_modules']:
        link = profile/rel
        if not link.exists():
            link.symlink_to(Path(rel).resolve(),target_is_directory=True)

    command = ['node','--stack-size=8192','--require',str(Path('test/idb_stub.js').resolve()),
               '--cpu-prof','--cpu-prof-name=run.cpuprofile',str(bundle),'-q']
    with (profile/'quick.log').open('wb') as log:
        status = subprocess.run(command, cwd=profile, env={**os.environ,'QCHECK_SEED':'42','NODE_PATH':str(Path('node_modules').resolve())},
                                stdout=log,stderr=subprocess.STDOUT).returncode
    print('status',status)
raw = json.loads((profile/'run.cpuprofile').read_text())
nodes = {n['id']:n for n in raw['nodes']}
hits = Counter(raw['samples'])
def count(root):
    stack = [root]
    total = 0
    while stack:
        i = stack.pop()
        total += hits[i]
        stack.extend(nodes[i].get('children',[]))
    return total
program = [i for i,n in nodes.items()
           if n['callFrame']['lineNumber']==functions[0] and
           n['callFrame']['functionName']=='program']
print('program frames',len(program),'inclusive',sum(map(count,program)),
      'total',len(raw['samples']),'duration us',raw['endTime']-raw['startTime'])
for i in program[:2]:
    print(nodes[i]['callFrame'])

# Count each sample at most once, including any recursive entry.
def within(roots):
    stack = list(roots)
    seen = set()
    while stack:
        i = stack.pop()
        if i not in seen:
            seen.add(i)
            stack.extend(nodes[i].get('children',[]))
    return sum(hits[i] for i in seen)

def named(pred):
    return [i for i,n in nodes.items() if pred(n['callFrame']['functionName'])]

helpers = named(lambda s:s.startswith('_menhir_'))
print('unique program',within(program), 'program with _menhir_ helpers',within(program+helpers))
print('parse_program by name',within(named(lambda s:s=='parse_program')))
print('gc',within(named(lambda s:s=='(garbage collector)')))
