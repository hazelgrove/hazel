"""Recheck the first differing scalar as part of a grapheme, plus legacy escapes."""
import os
import run

dest = run.tmp/'boundary'
dest.mkdir(exist_ok=True)
run.out = dest
os.environ['OCAMLRUNPARAM'] = 'l=65536'
inputs = [('x', 'a\u05c8x'), ('x','a\u0301x'), (r'\q|.', '😀'), (r'^.\q$', '😀q'),
          ('^.$','😀'), (r'\p{M}', '\u05c8'), ('$', '😀')]
with (dest/'inputs').open('w') as stream:
    for p,s in inputs:
        print(p.encode().hex(),s.encode().hex(),0,sep='\t',file=stream)
run.batch([(t, 'open', '', dest/'inputs') for t in [*run.targets,'corvus']] +
          [('native','memo',''), ('native','depth','.layers','layers','200000'),
           ('native','depth','.list','list','200000')])
for f in sorted(dest.iterdir()):
    if f.is_file() and f.stat().st_size:
        print(f.name, f.read_text()[:600])
