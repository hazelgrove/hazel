from pathlib import Path
import json,sys
if not __debug__:raise RuntimeError('assertions required')
cases=[(400,'refs1',['rename99']),(400,'many1',['renameMany']),(1600,'refs1',['rename799']),
       (400,'direct1',['rename99','renameMany']),(1600,'direct1',['rename799'])]
for n,tag,shapes in cases[:int(sys.argv[1]) if sys.argv[1:] else None]:
 d=Path(f'chain{n}-{tag}')
 rows=list(map(json.loads,(d/'rows.jsonl').read_text().splitlines()))
 log=(d/'browser.log').read_text()
 assert 'DIAGNOSTIC MISMATCH' not in log and 'Traceback' not in log and 'ERROR Array' not in log
 assert [r['shape'] for r in rows]==shapes
 for r in rows:
    many=r['shape']=='renameMany'
    assert r['trial']==r['level']==0 and len(r['rows'])==6
    for i,x in enumerate([r['initial']]+r['rows']):
        assert [z['method'] for z in x['nested']]==['Fresh','Fresh']
        assert set(x['audit'])=={'1','2'} and all(v['diag']['ok'] and v['elab']['ok'] for v in x['audit'].values())
        a=x['audit']['1'];rev=a['reverse'];t=a['scopeCounts']
        assert all(ok and actual==expected for actual,expected,ok in rev['matched'])
        assert t['view']==[0,0,0] and t['finishes']==n
        if tag=='direct1':assert t['discovered']==(2 if i else n)
        if not i:continue
        assert t['steps']==t['cuts']==(51 if many else 2) and t['puts']==1
        assert t['contexts'][0]==(0 if i==2 else t['contexts'][1]-5)
        assert rev['calls']==1 and len(rev['matched'])==3 and not x['reads']['n']
        assert rev['visits']==(151 if many else 4)
        assert rev['matched'][-1][0]==((101 if many else 2) if i%2 else 1)
    print(n,tag,r['shape'],'six highlight queries matched Fresh')
