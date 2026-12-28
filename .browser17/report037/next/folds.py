"""Count per-entry callback invocations in the visible answer wrapper, audit only."""
from pathlib import Path
p=Path('cross')
extra=r'''
import re
for func,labels in [('aS4',['errors']),('bbV',['warnings']),('beR',['optional','projection'])]:
    offset37=src.index('function\n'+func+'(')
    for label in labels:
        m=re.compile(r'L\(n5,function\(\w,\w,\w\)\{').search(src,offset37)
        assert m and m.end()-offset37<650
        offset37=m.end()
        src=src[:offset37]+f'if(globalThis.__diag37)globalThis.__diag37.{label}=(globalThis.__diag37.{label}||0)+1;'+src[offset37:]
'''
(p/'foldcounts.py').write_text((p/'count37.py').read_text().replace('js.chmod(0o644)',extra+'\njs.chmod(0o644)').replace('8386','8394'))
(p/'foldcounts.sh').write_text((p/'count37.sh').read_text().replace('8386','8394').replace('count37.py','foldcounts.py'))
