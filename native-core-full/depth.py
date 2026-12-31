"""One independent process per stack probe. Stop at the requested brackets."""
from concurrent.futures import ThreadPoolExecutor
from pathlib import Path
from itertools import product
import os,resource,subprocess
resource.setrlimit(resource.RLIMIT_CORE,(0,0))
print(resource.getrlimit(resource.RLIMIT_STACK))
out=Path(os.environ['TMPDIR'])/'depth'
out.mkdir(exist_ok=True)
def probe(data):
    backend,stack,kind,n=data
    args = ['node','--require',str(Path('test/idb_stub.js').absolute())]
    if stack:
        args += [f'--stack-size={stack}']
    args += [Path(os.getenv('DUNE_BUILD_DIR','_build'))/f'default/native-core-full/stack_probe.bc.{backend}',kind,str(n)]
    log = out/('-'.join(map(str,data))+'.log')
    with log.open('wb') as f:
        rc = subprocess.run(args,stdout=f,stderr=subprocess.STDOUT).returncode
    msg=log.read_text(errors='replace')
    marker = f'ok {kind} {n}'
    if rc==0 and marker not in msg:
        raise ValueError(log)
    return (*data,rc,next((s[:120] for s in msg.splitlines() if 'RangeError' in s or marker in s),msg[-120:]))
with ThreadPoolExecutor(int(os.environ['STEVEDORE_THREADS'])) as pool:
    for row in pool.map(probe,product(['js','wasm.js'],[0,4096,8192],['layers','bounce'],[1000,10000,50000])):
        print(*row,sep='\t',flush=True)
