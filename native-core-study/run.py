"""Run in one Steve reservation. Each command gets a fresh process and log."""
from concurrent.futures import ThreadPoolExecutor
from pathlib import Path
import os, resource, subprocess, sys

tmp = Path(os.environ['TMPDIR'])
samples = tmp/'samples'
out = tmp/'observed'
out.mkdir(exist_ok=True)
build = tmp/'slice/_build/default'
resource.setrlimit(resource.RLIMIT_CORE, (0,0))
node = ['node','--stack-size=8192','--require',str(Path('test/idb_stub.js').resolve())]
targets = {'native':[build/'native/main.exe'], 'js':node+[build/'js/main.bc.js'],
           'wasm':node+[build/'wasm/main.bc.wasm.js']}
workers = int(os.environ.get('STEVEDORE_THREADS','6'))

def run(key):
    target, job, suffix, *args = key
    name = out/(target+'.'+job+suffix)
    env = os.environ.copy()
    args = list(args)
    if target == 'corvus':
        env['CORVUS'] = '1'
        target = 'native'
    if job == 'depth' and target == 'native' and suffix.endswith('low'):
        env['OCAMLRUNPARAM'] = 'l=262144'
    with name.open('wb') as f, Path(str(name)+'.err').open('wb') as e:
        cmd = targets[target] + ([job] if job else []) + args
        status = subprocess.run(cmd, stdout=f, stderr=e, env=env, timeout=180).returncode
    print(name.name, status, name.stat().st_size, flush=True)
    if status and job != 'depth':
        raise RuntimeError(str(name))
    return status

def batch(jobs):
    with ThreadPoolExecutor(max_workers=workers) as pool:
        list(pool.map(run,jobs))

def corpus():
    files = dict(line.split('\t') for line in (samples/'programs').read_text().splitlines())
    offsets = {f:[] for f in files}
    for row in (out/'js.lex').read_text().splitlines():
        f, i, j, ok = row.split('\t')
        offsets[f].append((int(i),int(j),ok))
    with (samples/'corpus').open('w') as fp:
        for f, raw in files.items():
            data = bytes.fromhex(raw)
            # Include skipped spans (comments and whitespace), recombining
            # adjacent error bytes before decoding an unrecognized scalar.
            pos = 0
            for i,j,ok in offsets[f]:
                if ok == 'false':
                    continue
                for chunk in [data[pos:i],data[i:j]]:
                    if chunk:
                        print(f,chunk.decode().encode().hex(),sep='\t',file=fp)
                pos = j
            if pos < len(data):
                print(f,data[pos:].decode().encode().hex(),sep='\t',file=fp)
    (samples/'all').write_bytes((samples/'corpus').read_bytes()+(samples/'tokens').read_bytes())

def compare():
    batch([(t,'lex','',samples/'programs') for t in targets])
    corpus()
    files = dict(parse='programs',tokens='all',small='open',open='open',
                 big='big',float='float',math='math',read='read')
    jobs = [(t,j,'',samples/f) for j,f in files.items() for t in targets]
    jobs += [(t,j,'') for t in targets for j in ('machine','memo')]
    jobs += [('corvus',j,'',samples/files[j])
             for j in ('tokens','open','parse')]
    if os.getenv("SWEEP"):
        jobs += [(t,"scalars","") for t in [*targets,"corvus"]]
    batch(jobs)

def bench():
    def trials(tag, count):
        batch([(target,'bench',tag+str(i),samples/'programs','50')
               for i in range(count) for target in targets])
    trials('.repeat',2)
    trials('.trial',3)

def depth():
    jobs = [(t,'depth',f'.{task}.{n}',task,str(n))
            for task in ['list','layers','flat','bounce']
            for n in [10000,50000,100000,200000] for t in targets]
    jobs += [('native','depth',f'.{task}.{n}.low',task,str(n))
             for task in ['list','layers'] for n in [10000,200000]]
    batch(jobs)

if __name__ == '__main__':
    if sys.argv[1] == 'smoke':
        batch([(t,'','smoke') for t in targets])
    elif sys.argv[1]=='bench':
        bench()
    elif sys.argv[1]=='depth':
        depth()
    else:
        compare()
