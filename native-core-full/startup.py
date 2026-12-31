"""Run in an allocation. Fresh processes, input caches warm, no test cases."""
import json,os,subprocess,time,sys
from pathlib import Path

web = Path(os.getenv('DUNE_BUILD_DIR','_build')).absolute()/'default/test'
out = Path(os.environ['TMPDIR'])/sys.argv[1]
out.mkdir()
os.environ['NODE_COMPILE_CACHE'] = str(web.parents[1]/'node-compile-cache')
base = ['node','--stack-size=8192','--require',web/'idb_stub.js']
targets = {'js': web/'haz3ltest.bc.js', 'wasm': web/'haz3ltest.bc.wasm.js',
           'native': out.parent/'native/_build/default/test/cut.exe'}

def probe(i,name,cmd):
    with (out/f'{i}-{name}.log').open('wb') as log:
        t = time.monotonic()
        proc = subprocess.Popen(cmd,stdout=log,stderr=subprocess.STDOUT)
        _,status,ru = os.wait4(proc.pid,0)
        proc.returncode = os.waitstatus_to_exitcode(status)
        wall = time.monotonic()-t
    if proc.returncode:
        raise ValueError((name,proc.returncode))
    cpu = ru.ru_utime+ru.ru_stime
    if name.startswith('compile'):
        data=json.loads((out/f'{i}-{name}.log').read_text())
        cpu,wall=data['cpu'],data['wall']
    print(i,name,cpu,wall,sep='\t',flush=True)

print('trial','operation','cpu','wall',sep='\t')
for i in range(4):
    probe(i,'node',['node','-e',''])
    probe(i,'stub',base+['-e',''])
    for engine in sys.argv[2:]:
        bundle = targets[engine]
        if engine != 'native':
            for f in [bundle]+(sorted(web.glob('haz3ltest*.assets/*.wasm')) if engine=='wasm' else []):
                probe(i,'compile-'+f.name,['node','native-core-full/compile.cjs',f])
        probe(i,engine+'-help',([] if engine=='native' else base)+[bundle,'--help=plain'])
