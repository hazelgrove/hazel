from pathlib import Path
p=Path('cross')
s=(p/'reads37.py').read_text().replace('8407','8408')
s=s.replace('js.chmod(0o644)',Path('reverse/patch').read_text()+'\njs.chmod(0o644)')
(p/'refs37.py').write_text(s)
(p/'refs37.sh').write_text((p/'reads37.sh').read_text().replace('reads37.py','refs37.py').replace('8407','8408'))
s=s.replace("        if shape.startswith('rename'): return base", """        if shape=='renameMany':
            for j in range(3,153,3):base=base.replace(f'a{j} = 1 in',f'a{j} = a + a in')
            return base.replace('a0 = 1 in','a = 7 in').replace('b0 = a0 in','a0 = 1 in')
        if shape.startswith('rename'): return base""")
(p/'refs37.py').write_text(s)
