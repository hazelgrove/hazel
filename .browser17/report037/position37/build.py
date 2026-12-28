from pathlib import Path
p=Path('cross')
s=(p/'item37.py').read_text().replace('8410','8412')
s=s.replace("        if shape=='renameMany':", """        if shape=='renameMissing':
            return base.replace('a99 = 1 in','a99 = a + 1 in').replace('a0 = 1 in','z = 7 in').replace('b0 = a0 in','a0 = 1 in')
        if shape=='renameMany':""")
s=s.replace('js.chmod(0o644)',Path('position37/patch').read_text()+'\njs.chmod(0o644)')
(p/'position37.py').write_text(s)
(p/'position37.sh').write_text((p/'item37.sh').read_text().replace('item37.py','position37.py').replace('8410','8412'))
