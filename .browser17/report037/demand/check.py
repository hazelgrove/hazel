"""Validate root checks against recorded sources, ordered oracle answers and controls."""
from pathlib import Path
import json,sys
if not __debug__:raise RuntimeError('Keep assertions enabled')
sys.path.insert(0,'next')
from analyze import known,scale_hash
modes=['Ordinary','StandingWasm','StandingWasmRoot']
cases=[(400,'rootcheck',['two'],modes),(1600,'rootcheck',['two'],modes),
       (400,'rootfan',['fan'],modes[-1:]),(400,'rootend',['end'],modes[-1:]),
       (400,'rootnames',['rename99','rename199'],modes[-1:])]
def check(n,tag,shapes,policies):
 d=Path(f'chain{n}-{tag}')
 rows=list(map(json.loads,(d/'rows.jsonl').read_text().splitlines()))
 log=(d/'browser.log').read_text()
 assert 'Traceback' not in log and 'CONSOLE uncaught' not in log
 assert log.count('SUMMARY chain')==len(rows) and log.count('POWER ')==2*len(rows)
 assert [(v['shape'],v['policy'].split('-')[0]) for v in rows]==[(s,m) for s in shapes for m in policies]
 for r in rows:
    sh=r['shape'];mode=r['policy'].split('-')[0]
    assert r['trial']==0 and r['level']==0
    expected=scale_hash(n,sh,False) if sh in ['fan','two'] else known[sh]
    assert [r['original']]+[x['sha'] for x in r['rows']]==expected
    for i,x in enumerate([r['initial']]+r['rows']):
        assert [(a['method'],a['pass']) for a in x['nested']]==[('Fresh',1),('Fresh',2)]
        assert set(x['audit'])=={'1','2'}
        for lane,v in x['audit'].items():
            assert v['elab']['ok'] and v['hasType']
            if sh=='fan' and i==1 and lane=='1':
                assert v['n']==v['expected']==50 and v['sameSet37'] and not v['diag']['ok']
                print('50 readers ordered',v['diag']['ok'],'equal as serialized multiset',v['sameSet37'])
            else:assert v['diag']['ok'],(tag,i,lane,v['diag'])
        if i:assert all(all(v.values()) for v in x['parseChecks'])
        if mode==modes[-1]:
            clean=x['audit']['1']['clean37']
            # The independent fold oracle runs after the clean request in this audit.
            assert [clean[k] for k in ('built','shared','emit','cons')]==[0,1,0,0]
        if tag=="rootnames":
            if i:assert x['reuses']==397
            if i==len(r['rows']):print(n,sh,'all ordered audits passed')
            continue
        [c]=[v for v in x['cells'] if not v['hidden']]
        t=c['traffic']
        if tag=='rootcheck':
            visits=4*n+1 if not i or mode==modes[1] else 11
            if mode==modes[-1]:
                assert t['built']==4*n+1 if not i else 0<t['built']<128
                visits=0
            assert t.get('errors',0)==t.get('warnings',0)==visits
            if i and mode!=modes[0]:assert (t['inputs'],t['steps'],t['frames'])==(1,3,0)
            if mode==modes[0]:assert t['dsRoot']==1
        if tag=='rootend' and i:assert t['frames']==400
        if mode==modes[-1]:assert not t.get('errors') and not t.get('warnings')
        print(n,sh,mode,i,*[t.get(k,0) for k in ('errors','warnings','built','shared','emit','cons','frames')])
if __name__=='__main__':
 for args in cases[:int(sys.argv[1]) if sys.argv[1:] else None]:check(*args)
