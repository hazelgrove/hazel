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
for shape in ['chain', 'small', 'large']:
    for rep in range(6):
        for label in clients[rep%5:]+clients[:rep%4]:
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
