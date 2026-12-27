"""Run each client in a separate Node process, alternating first position."""
import os
import subprocess as sp

clients = ['cache', 'cache3', 'direct', 'persistent', 'dev']
cmd = ['node','--max-old-space-size=8192','--stack-size=500000','--require',
       './_build/default/test/idb_stub.js','./_build/default/test/haz3ltest.bc.js',
       'test','StaticsAdapton','-v']
probe = sp.run(cmd, env=dict(os.environ, CLIENT='editor'), stdout=sp.PIPE,
               stderr=sp.STDOUT, text=True)
if probe.returncode or 'EDITOR verified' not in probe.stdout:
    print(probe.stdout[-3000:])
    raise RuntimeError('editor history')
print('EDITOR verified undo redo branch', flush=True)
from statistics import median
intervals = {
    "opening": [0], "edits": [1,3,5,7,9,11], "undos": [2,4,6,8,10,12],
    "head_type_change": [3], "undo_head": [4], "redo": [15],
    "fork": [17], "undo_twice_last_step": [20], "after_undo": [21],
    "session": range(23)
}
for shape in ['chain', 'small', 'large']:
    # Sample one action before the end so client state is still needed.
    for label in clients:
        mem = sp.run(['node', '--expose-gc', '--require', './.experiment17/heap.cjs', *cmd[1:]],
                     env=dict(os.environ, SHAPE=shape, PAIRS='500', ROUND='-1', CLIENT=label),
                     stdout=sp.PIPE, stderr=sp.STDOUT, text=True)
        samples = [l for l in mem.stdout.splitlines() if l.startswith('POST_GC ')]
        if mem.returncode or len(samples)!=2:
            print(mem.stdout[-1200:])
            raise RuntimeError((shape, label, 'memory'))
        print('HEAP_BYTES', shape, label, *samples, flush=True)
    data = {name: [] for name in clients}
    for rep in range(len(clients) + 1):
        k = rep % len(clients)
        for label in clients[k:] + clients[:k]:
            env = dict(os.environ, SHAPE=shape, PAIRS='500', ROUND=str(rep), CLIENT=label)
            run = sp.run(cmd, env=env, stdout=sp.PIPE, stderr=sp.STDOUT, text=True)
            rows = [l for l in run.stdout.splitlines() if l.startswith('UNDO ')]
            if run.returncode or len(rows)!=23:
                print(run.stdout[-3000:])
                raise RuntimeError((shape, label, rep, len(rows)))
            for j,row in enumerate(rows):
                assert row.split()[1:6]==[shape,'1000',label,str(rep),str(j)]
                if label in ('cache', 'cache3') and (j in (2,4,6,8,10,12,14,15,16,19,22) or (label=='cache3' and j==20)):
                    assert int(row.split()[-1])==0, row
                print(row, flush=True)
            if rep:
                data[label].append([float(row.split()[6]) for row in rows])
    for label, samples in data.items():
        assert len(samples) == len(clients)
        for name, indices in intervals.items():
            ms = median(sum(t[i] for i in indices) for t in samples)
            print("MEDIAN_MS", shape, label, name, f"{ms:.6f}", flush=True)
