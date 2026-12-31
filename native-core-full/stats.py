"""Align individual cases, then group. Never drop a missing report or a failed case."""
import sys,json,csv,re
from pathlib import Path
from collections import Counter,defaultdict
import xml.etree.ElementTree as ET
fields = 'cpu wall nodes typeVisits transitions editorWork tiles pieces'.split()

def read(d):
    counts = Counter()
    all_rows = {}
    for path in sorted(d.glob('*.times.work')):
        # Same handling of XML 1.0 control characters as test/merge_junit.js.
        raw = (d/(path.name.split('.')[0]+'.xml')).read_bytes()
        # SuiteRunner maps CRLF to two spaces, XML would fold it to one.
        raw = raw.replace(b'\r\n', b'  ')
        xml = ET.fromstring(re.sub(rb'&#(?:[0-8]|1[124-9]|2[0-9]|3[01]);',b'?',raw))
        rows = list(csv.reader(path.open(),delimiter='\t',quoting=csv.QUOTE_NONE))
        cases = list(xml.iter('testcase'))
        if len(rows)!=len(cases):
            raise ValueError((path,len(rows),len(cases)))
        for (suite,index,label,cpu,elapsed,*work),case in zip(rows,cases):
            plain = lambda s: re.sub(r'[\t-\r]', ' ', s)
            if (plain(case.get('classname')) != 'HazelTests.'+suite
                    or plain(case.get('name')) != label):
                raise ValueError((suite,label,case.attrib))
            key = (suite,int(index),label)
            state = next((tag for tag in ['error','failure','skipped'] if case.find(tag) is not None),'pass')
            if key in all_rows:
                raise ValueError(('repeated index',key))
            all_rows[key] = (state,[float(cpu),float(elapsed),*map(int,work)])
            counts[state]+=1
    if not counts:
        raise ValueError('no results '+str(d))
    total=json.loads((d/'total.json').read_text())
    expected = len(total['codes']) - int((d/'merge.json').exists())
    if len(list(d.glob('*.times.work'))) != expected:
        raise ValueError(('incomplete shards',d,expected))
    print(d.name,total,counts)
    return all_rows

def report(folder):
    with (folder/'groups.tsv').open('w') as out,(folder/'diff.tsv').open('w') as diffs, (folder/'cases.tsv').open('w') as cases:
        print('run','suite','cases',*fields,sep='\t',file=out)
        print('run','suite','index','title','state',*fields,sep='\t',file=cases)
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
                    print(d.name,*key,state,*metrics,sep='\t',file=cases)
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
