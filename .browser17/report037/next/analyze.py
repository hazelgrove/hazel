"""Check and summarize the new Report 037 experiments. Run from kit root."""
from pathlib import Path
from statistics import median
import json,hashlib,sys,os
if not __debug__:raise RuntimeError('Keep assertions enabled')
out=Path(__file__).resolve().parent
known=json.loads((out.parent/'breadth/hashes.json').read_text())
def series(n,tag,shapes,modes,trials=(1,2,0),profile=False):
 p=Path(f'chain{n}-{tag}')
 log=(p/'browser.log').read_text()
 rows=list(map(json.loads,(p/'rows.jsonl').read_text().splitlines()))
 assert not any(s in log for s in ('Traceback','CONSOLE uncaught','ERROR ')),tag
 assert log.count("DIAGNOSTIC MISMATCH")==int("fan" in shapes)
 power=[x for x in log.splitlines() if x.startswith('POWER ')]
 assert len(power)==len(rows)*2 and log.count('SUMMARY chain')==len(rows)
 if not os.environ.get('REPORT_PORTABLE'):assert all("['1', 'balanced'] 140.0.7339.16" in x for x in power)
 plan=[(sh,t,m) for sh in shapes for t in trials for m in (modes[::-1] if t==2 else modes)]
 assert [(r['shape'],r['trial'],r['policy'].split('-')[0]) for r in rows]==plan,(tag,len(rows))
 result={};sign={}
 for r,(sh,t,m) in zip(rows,plan):
    assert r['initial']['path']==['selected','linear'] and r['level']==0 and r['name']==f'chain{n}'
    a=result.setdefault(sh,{}).setdefault(m,{})
    seq=[]
    for i,x in enumerate([r['initial']]+r['rows']):
        sig=x['sha'] if i else r['original']
        if tag!="wrapper" and n==400 and sh in known and tag!='negative':assert sig==known[sh][i]
        if tag in ('wrapper','fan','scaled','fancheck','longsize','sizeprobe'):
            assert sig==scale_hash(n,sh,tag=='sizeprobe')[i],(n,sh,i)
        assert [(v['method'],v['pass']) for v in x['nested']]==[('Fresh',1),('Fresh',2)]
        diag=[e for e in x['events'] if e['name']=='refresh'][-1]['args'][:4]
        assert (sig,diag)==sign.setdefault((sh,i),(sig,diag))
        if not t:
            assert i or x['snapshot']
            assert set(x['audit'])=={'1','2'}
            if sh=='fan' and m==standing and i==1:
                v=x['audit']['1']
                assert not v['diag']['ok'] and v['diag']['path']=='.0.2' and v['n']==v['expected']==50
                assert v['elab']['ok'] and x['audit']['2']['diag']['ok'] and x['audit']['2']['elab']['ok']
            else:assert all(v['elab']['ok'] and v['diag']['ok'] and v['hasType'] for v in x['audit'].values())
            if i:assert all(all(v.values()) for v in x['parseChecks'])
        cells=[c for c in x['cells'] if not c['hidden']]
        assert cells and all(c['ds'] for c in cells)
        action=dict(check=0,cell=0,encode=0,requests=[],reuse=0,counts=diag)
        for c in cells:
            gap=c['gap']; [(b,w)]=[(b,d) for k,b,d,z in gap if k=='matched']
            assert c['start']<=b and b+w<=c['end']+1e-5 and w>0
            if not t and not profile:assert [d for k,b,d,z in gap if k=='clocks']==[0]
            action['cell']+=c['ms'];action['check']+=w
            if profile:
                if m=='Ordinary':action['visits']=c['dsWork']['visited']
                else:action.update({k:v for k,v in c['traffic'].items() if k in ('names','steps','inputs','frames')})
            if tag=='wrapper':
                traffic=c['traffic']
                for field in ['errors','warnings','optional','projection']:
                    action[field]=traffic.get(field,0)
                    assert action[field]==(4*n+1 if field in ('errors','warnings') else 0)
                if i:assert (action['steps'],action['inputs'],action['frames'])==(3,1,0)
            if not t:action['verified']=c['verified']
            for k,start,d,z in gap:
                if k in ('whole','pieces'):
                    assert start>=b+w-1e-5
                    action['requests'].append(k);action['encode']+=d
                elif k=='split37':
                    assert z==1201 and d==(399 if i else 0)
                    action['reuse']=d
                elif k=='uses37':action['uses']=[d,z]
                elif k=='prefix37':action['prefix']=d
            if c.get('finishes'):action['finish']=c['finishes']
        if tag in ('split-pair','wire3'):
            route='whole' if m=='StandingWasm' else 'pieces'
            assert action['requests']==([route] if i<=4 else [])
            if m.endswith('Split') and 1<=i<=4:assert action['reuse']==399
        if tag=='scoped-pair' and i and m!='Ordinary':
            assert x['reuses']==397
            assert action['uses']==([0,1] if i in (1,3,5) else [1,0]),(sh,m,i,action['uses'])
        if tag=='fold-pair' and i and m.endswith('Fold'):assert action['finish']['hit']==400 and action['prefix']==400
        if tag=='negative' and i:assert action['finish']['hit']==0 and action['finish']['miss']==400
        seq.append({k:round(v,4) if type(v)==float else v for k,v in action.items()})
    count=3 if tag=='negative' else 2 if tag in ('wrapper','scaled','fancheck','longsize','fan') else 6 if sh.startswith('rename') else 5 if sh=='end' else 7
    assert len(seq)==count+1
    a[t]=dict(actions=seq,heap=[round(r[k]['MiB'],1) for k in ('before','after')])
 if tag=='wire3':assert log.count('CONSOLE ASSEMBLED37 1201')==5
 return result
def scale_hash(n,sh,long):
 sites=[(n//2-1)*j//50 for j in range(1,51)] if sh=='fan' else [n//2-1]
 ls=[]
 for i in range(n//2):
    a=f'b0 + b{i-1}' if i in sites else '1'
    b='a0' if i==0 else 'a1' if i==1 else f'a{i} + b{i-1}'
    ls.extend([f'let a{i} = {a} in',f'let b{i} = {b} in'])
 s='\n'.join(ls+[f'b{n//2-1} + 5'])
 edits=['1','12','123','1234','1234.5','1234','1234.5','1234'] if long else ['1','1.5','1']
 return [hashlib.sha256(s.replace('a0 = 1 in',f'a0 = {v} in').encode()).hexdigest() for v in edits]
def metrics(r,key='check',idx=None):
 runs=[r[t]['actions'] for t in (1,2)]
 if idx is None:idx=range(1,len(runs[0]))
 return [round(v,4) for v in [median(seq[0][key] for seq in runs),median(seq[i][key] for seq in runs for i in idx),*(sum(seq[i][key] for i in [0,*idx]) for seq in runs)]]
ordinary='Ordinary';standing='StandingWasm';prefix='PrefixWasm'
jobs=[(400,'split-pair',['two'],[ordinary,standing,standing+'Split']),(400,'wire3',['two'],[standing+'Split'],[0]),(1600,'sizeprobe',['two'],[ordinary,standing,prefix],[0],True),(400,'scoped-pair',['rename99','rename199'],[ordinary,prefix,standing]),(400,'fold-pair',['end'],[ordinary,standing,standing+'Fold']),(400,'negative',['end'],[standing+'Fold'],[0])]
jobs += [(n,"fancheck",["fan"],[ordinary,standing],[0],True) for n in (400,1600)] + [(400,"fan",["fan"],["Cold",ordinary,standing]),(1600,"scaled",["two","fan"],["Cold",ordinary,standing])]
jobs += [(n,'wrapper',['two'],[standing],[0],True) for n in (400,1600)]
def summarize(jobs):
 data={}
 for args in jobs:
    n,tag,shapes,modes,*_=args
    dest=data[f'{n}-{tag}']=series(*args)
    for sh,group in dest.items():
        for m,r in group.items():
            if sh=="fan" and m==standing:print(n,tag,"excluded, diagnostic mismatch")
            elif 1 in r:print(n,tag,sh,m,metrics(r),*([metrics(r,'encode',range(1,5)),metrics(r,'cell')] if tag=='split-pair' else []))
            else:print(n,tag,sh,m,'audit OK')
 return data
if __name__=='__main__':
 data=summarize(jobs[:int(sys.argv[1])] if len(sys.argv)>1 else jobs)
 (out/'summary.json').write_text(json.dumps(data,indent=1))
