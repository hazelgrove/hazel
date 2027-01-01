"""Inside a Steve allocation. The working copy is a disposable git archive.
Give each compiler a fresh Dune directory and empty enabled cache. The
source edit changes one diagnostic in the copy and forces a real relink.
"""
from pathlib import Path
import os
import resource
import subprocess
import sys
import time

out = Path(os.environ['TMPDIR']) / sys.argv[1]
out.mkdir()
root = Path.cwd()
jobs = int(os.environ['STEVEDORE_THREADS'])
modes = {
    'js': ['test/idb_stub.js', 'test/haz3ltest.bc.js'],
    'wasm': ['test/idb_stub.js', 'test/haz3ltest.bc.wasm.js'],
    'mixed': ['test/idb_stub.js', 'test/haz3ltest.bc.js', 'test/haz3ltest.bc.wasm.js'],
    'native': ['test/cut.exe'],
}

def seconds():
    r = resource.getrusage(resource.RUSAGE_CHILDREN)
    return r.ru_utime + r.ru_stime

def sample(tag, phase):
    # Linux host totals let the reader check for interference from other jobs.
    with open('/proc/stat') as stat:
        cpu = stat.readline().strip()
    print(tag, phase, time.time(), *os.getloadavg(), cpu, file=sys.stderr, flush=True)

def timed(tag, cmd, cwd):
    sample(tag, 'start')
    with (out/(tag+'.log')).open('wb') as log:
        cpu, t = seconds(), time.monotonic()
        code = subprocess.call(cmd, cwd=cwd, stdout=log, stderr=subprocess.STDOUT)
        wall, used = time.monotonic()-t, seconds()-cpu
    sample(tag, 'end')
    print(tag,code,used,wall,jobs,sep='\t',flush=True)
    if code:
        raise SystemExit(code)

def build(mode):
    d = out / mode
    d.mkdir()
    os.environ.update(TMPDIR=str(d), DUNE_CACHE_ROOT=str(d/'cache'),
                      HAZEL_TEST_SHARDS=str(jobs), QCHECK_SEED='42')
    os.environ.pop('DUNE_BUILD_DIR', None)
    if mode == 'native':
        timed('extract', ['python3','native-core-full/native.py'],root)
        src = d/'native'
    else:
        src = d/'src-tree'
        src.mkdir()
        with subprocess.Popen(['git','archive','HEAD'], stdout=subprocess.PIPE) as archive:
            subprocess.run(['tar','-x','-C',str(src)],stdin=archive.stdout,check=True)
            if archive.wait():
                raise RuntimeError('incomplete archive')
        (src/'node_modules').symlink_to(root/'node_modules')
    for state in ['clean','edit']:
        tag = mode+'-'+state
        if state == 'edit':
            p = src/'src/language/statics/Statics.re'
            s = p.read_text()
            msg = 'Invalid sort for pattern.'
            assert s.count(msg) == 1
            p.write_text(s.replace(msg,'Invalid pattern sort.'))
        if mode == 'ci':
            timed(tag,['make','ci-test-quick'],src)
        else:
            timed(tag,['dune','build','--profile','release',*modes[mode]],src)
            if mode in ('js','mixed'):
                timed(tag+'-run',['python3','native-core-full/run.py',state,mode,
                                  '--shards',str(jobs)],src)

print('task','exit','cpu','wall','cores',sep='\t',flush=True)
for mode in sys.argv[2:]:
    build(mode)
