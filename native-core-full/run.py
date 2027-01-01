"""Run inside one Steve allocation. Named runs can include slow tests.
Without a name, -q is mandatory. Trials alternate, pilots run concurrently.
"""
import argparse
import json
import os
import re
import resource
import subprocess
import time
from concurrent.futures import ThreadPoolExecutor
from pathlib import Path

tmp = Path(os.environ['TMPDIR'])
web = Path(os.getenv('DUNE_BUILD_DIR','_build')).absolute()/'default/test'
bins = {'js':web/'haz3ltest.bc.js', 'wasm':web/'haz3ltest.bc.wasm.js',
        'native':tmp/'native/_build/default/test/cut.exe'}
args = argparse.ArgumentParser()
args.add_argument('batch')
args.add_argument('engines', nargs='+', choices=[*bins, 'split', 'mixed'])
args.add_argument('--match')
args.add_argument('--families',nargs='+',choices=['statics','elaboration','evaluator'])
args.add_argument('--cases')
args.add_argument('--full-groups',action='store_true')
args.add_argument('--stack',default='8192')
args.add_argument('--rounds',type=int,default=1)
args.add_argument('--shards',type=int,default=1)
args.add_argument('--turns',action='store_true')
a = args.parse_args()
if {'split','mixed'}.intersection(a.engines) and (a.match or a.families or a.shards < 2):
    args.error('a partition requires a whole quick run with two or more shards')
if a.families:
    if a.match:
        args.error("choose families or a regex")
    manifest = (tmp/'manifest.tsv').read_text().splitlines()
    titles = [name for family,name,count in (row.split('\t') for row in manifest)
              if family in a.families]
    if not titles or len(set(titles)) != len(titles):
        args.error("empty or ambiguous suite selection")
    a.match = '^('+'|'.join(re.escape(s).replace(r'\ ', ' ') for s in titles)+')$'
if (a.full_groups or a.cases) and not a.match:
    args.error("name full groups")
out = tmp/a.batch
out.mkdir()
resource.setrlimit(resource.RLIMIT_CORE,(0,0))
print(subprocess.check_output(['uptime'],text=True),flush=True)

def command(engine):
    if engine == 'native':
        cmd = [bins[engine]]
    else:
        flags = [] if a.stack=='default' else ['--stack-size='+a.stack]
        cmd = ['node',*flags,'--require',web/'idb_stub.js',bins[engine]]
    if a.match:
        cmd.extend(['test',a.match])
    if a.cases:
        cmd.append(a.cases)
    if not a.full_groups:
        cmd.append('-q')
    return cmd

def timed(cmd,env,path):
    with path.with_suffix('.log').open('wb') as log:
        start = time.monotonic()
        p = subprocess.Popen(cmd,env=env,stdout=log,stderr=subprocess.STDOUT)
        _,code,ru = os.wait4(p.pid,0)
        p.returncode = os.waitstatus_to_exitcode(code)
        elapsed = time.monotonic() - start
    result = dict(exit=p.returncode, wall=elapsed, user=ru.ru_utime, system=ru.ru_stime,
                  cpu=ru.ru_utime+ru.ru_stime,maxrss=ru.ru_maxrss,cmd=list(map(str,cmd)))
    path.with_suffix('.json').write_text(json.dumps(result)+'\n')
    print(path.parent.name,path.name,p.returncode,'wall %.3f CPU %.3f'%(elapsed,result['cpu']),flush=True)
    return result

def shard(engine,d,i):
    path = d/str(i)
    count = a.shards
    part = ''
    if engine in ('mixed', 'split'):
        # Reserve the last process for the cases that require JavaScript.
        if i == count-1:
            engine, part, i, count = 'js', 'js', 0, 1
        else:
            engine = 'wasm' if engine == 'mixed' else 'js'
            part, count = 'portable', count-1
    env = dict(os.environ, QCHECK_SEED=os.getenv('QCHECK_SEED','42'),
               HAZEL_STUDY_PART=part, HAZEL_TEST_SHARD=f'{i}/{count}', HAZEL_JUNIT_PATH=str(path)+'.xml',
               NODE_COMPILE_CACHE=str(web.parents[1]/'node-compile-cache'))
    if a.shards>1:
        env['HAZEL_LAW_REPORT'] = str(path)+'.laws'
    if engine=='native':
        env['HAZEL_MANIFEST'] = str(path)+'.manifest'
    return timed(command(engine),env,path)

def trial(pair):
    number,engine = pair
    d = out/f'{number:02d}-{engine}'
    d.mkdir()
    start = time.monotonic()
    with ThreadPoolExecutor(a.shards) as pool:
        jobs = list(pool.map(lambda i: shard(engine,d,i),range(a.shards)))
    if a.shards>1:
        jobs.append(timed(['node','test/merge_junit.js',d/'all.xml',d,
                           *(str(j['exit']) for j in jobs)],os.environ,d/'merge'))
    summary = dict(engine=engine, wall=time.monotonic()-start,
                   cpu=sum(j['cpu'] for j in jobs),codes=[j['exit'] for j in jobs])
    (d/'total.json').write_text(json.dumps(summary)+'\n')
    return summary

runs = list(enumerate(a.engines*a.rounds))
parallel = 1 if a.turns else len(runs)
if parallel*a.shards > int(os.environ.get('STEVEDORE_THREADS','1')):
    args.error('too few cores for concurrent processes')
with ThreadPoolExecutor(parallel) as pool:
    results = list(pool.map(trial,runs))
raise SystemExit(int(any(any(t['codes']) for t in results)))
