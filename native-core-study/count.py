"""Count individual field differences and retain witnesses, including failures."""
from pathlib import Path
from collections import Counter
from itertools import zip_longest
import os

tmp = Path(os.environ['TMPDIR'])
samples, data = tmp/'samples', tmp/'observed'
columns = {
    'tokens': 'comment bool undefined wild keyword typ_keyword operand operator begins_op int_shape float_shape livelit var unqualified ctr base_typ int float is_var is_unqualified implicit completion free unix escape unescape trim filename sanitize label clusters',
    'float': 'in print reread short_decimal of_float sint round floor ceil min max self_equal',
    'math': 'exp log log10 sqrt sin cos tan asin acos atan power',
    'big': 'a b quotient rem modulo to_float to_int compare poly_lt',
    'open': 'match replace search',
    'read': 'bigint float sint',
    'machine': 'bits lane0 lane1 lane2 string_hash pair_hash sample_shape',
    'parse': 'path calls result',
}
inputs = dict(tokens='all',parse='programs')
witness = (tmp/'outbox/examples.txt').open('w')

def pairs(field, target):
    with (data/('js.'+field)).open() as js, (data/(target+'.'+field)).open() as other:
        if field=='machine':
            print('JS',next(js).strip(),target,next(other).strip())
        for a,b in zip_longest(js,other):
            assert a and b, field
            yield a.rstrip('\n').split('\t'), b.rstrip('\n').split('\t')

def compare(field, target):
    names = columns[field].split()
    rows = (samples/inputs.get(field,field)).read_text().splitlines() if field!='machine' else range(10000)
    counts, examples, totals = Counter(), Counter(), Counter()
    for case, (a,b) in zip(rows,pairs(field,target),strict=True):
        assert len(a)==len(b)==len(names), (field,case,a,b)
        part = str(case).split('\t')[0] if field=='tokens' else field
        if field=='tokens' and part not in ['random','edge']:
            part = 'tutorial' if '.hzt' in part else 'hz'
        totals[part] += 1
        if a!=b:
            counts[part,'any'] += 1
        for key,x,y in zip(names,a,b):
            if x!=y:
                counts[part,key]+=1
                if examples[part,key]<2:
                    print(target,part,key,str(case)[:180],x[:350],y[:350],file=witness)
                    examples[part,key]+=1
    print(field,dict(totals),dict(counts))

def subset(target):
    keep = set()
    counts = Counter()
    with (data/(target+'.small')).open() as f:
        for example, (orig,_), small in zip((samples/'open').read_text().splitlines(),
                                            pairs('open',target), f, strict=True):
            p = bytes.fromhex(example.split('\t')[0]).decode()
            if small.strip() == 'unsupported':
                counts['excluded']+=1
            else:
                keep.add(p)
                counts['kept']+=1
                if small.rstrip('\n').split('\t')!=orig:
                    counts['different']+=1
                    print('small',target,example,orig,small,file=witness)
    print('common subset',sorted(keep),dict(counts))

def hand():
    counts = Counter()
    with (data/'native.hand').open() as h:
        for example,(orig,_),raw in zip((samples/'all').read_text().splitlines(), pairs('tokens','native'),h,strict=True):
            part = example.split('\t')[0]
            if part not in ['random','edge']:
                part = 'tutorial' if '.hzt' in part else 'hz'
            got = raw.strip().split('\t')
            for i,x in zip([6,7,8,11,12,13,14],got,strict=True):
                if orig[i]!=x:
                    if counts[part,i]<3:
                        print('hand',part,i,example,orig[i],x,file=witness)
                    counts[part,i]+=1
    print('hand',dict(counts))

for t in ['native','wasm']:
    print('Compared to JS:',t)
    for field in columns:
        compare(field,t)
    subset(t)
subset('js')
hand()
for t in ['js','native','wasm']:
    print(t,(data/(t+'.memo')).read_text().strip())
    print('roundtrip failures',sum(row[0]!=row[2] for row in
          (l.split('\t') for l in (data/(t+'.float')).read_text().splitlines())))
    print('bad mod',Counter(row[4] for row in (l.split('\t') for l in
          (data/(t+'.big')).read_text().splitlines()) if row[1].startswith('-')).most_common(2))
    print('lex',Counter(line.split('\t')[-1] for line in (data/(t+'.lex')).read_text().splitlines()))
