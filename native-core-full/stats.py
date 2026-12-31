"""Align individual cases, then group. Never drop a missing report or a failed case."""
import sys,json,csv
from pathlib import Path
from collections import Counter,defaultdict
import xml.etree.ElementTree as ET
fields = 'cpu wall nodes typeVisits transitions editorWork tiles pieces'.split()

def read(d):
    counts = Counter()
    all_rows = {}
    for path in sorted(d.glob('*.times.work')):
        xml = ET.parse(d/(path.name.split('.')[0]+'.xml'))
        rows = list(csv.reader(path.open(),delimiter='\t',quoting=csv.QUOTE_NONE))
        cases = list(xml.iter('testcase'))
        if len(rows)!=len(cases):
            raise ValueError((path,len(rows),len(cases)))
        for (suite,index,label,cpu,elapsed,*work),case in zip(rows,reversed(cases)):
            if case.get('classname') != 'HazelTests.'+suite:
                raise ValueError((suite,label,case.attrib))
            key = (suite,int(index),label)
            state = next((tag for tag in ['error','failure','skipped'] if case.find(tag)!=None),'pass')
            if key in all_rows:
                raise ValueError(('repeated index',key))
            all_rows[key] = (state,[float(cpu),float(elapsed),*map(int,work)])
            counts[state]+=1
    if not counts:
        raise ValueError('no results '+str(d))
    total=json.loads((d/'total.json').read_text())
    print(d.name,total,counts)
    return all_rows

def report(folder):
    with (folder/'groups.tsv').open('w') as out,(folder/'diff.tsv').open('w') as diffs:
        print('run','suite','cases',*fields,sep='\t',file=out)
        print('run','suite','index','title','field','first','now',sep='\t',file=diffs)
        base=None
        for d in sorted(p.parent for p in folder.glob('*/total.json')):
            rows=read(d)
            if base is None:
                base=rows
            changed=Counter()
            groups=defaultdict(list)
            for key in sorted(rows.keys()|base.keys()):
                state,metrics=rows.get(key,('missing',[]))
                before,prior=base.get(key,('missing',[]))
                if state!='missing':
                    groups[key[0]].append(metrics)
                    groups['*'].append(metrics)
                pairs=zip(['state',*fields[2:]],[before,*prior[2:]],[state,*metrics[2:]])
                for field,x,y in pairs:
                    if x!=y:
                        changed[field]+=1
                        print(d.name,*key,field,x,y,sep='\t',file=diffs)
            print('differences from first:',changed)
            for name,values in groups.items():
                print(d.name,name,len(values),*map(sum,zip(*values)),sep='\t',file=out)
for folder in sys.argv[1:]:
    report(Path(folder))
