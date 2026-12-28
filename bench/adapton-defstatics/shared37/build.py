from pathlib import Path
p=Path('cross')
s=(p/'lean37.py').read_text().replace('8386','8417')
s=s.replace("window.__cold37=v==='Cold';","window.__cold37=v==='Cold';window.__shared37=v==='Shared';")
s=s.replace("if not os.environ['SHAPES'].startswith('rename'):","if False:")
s=s.replace('js.chmod(0o644)',Path('shared37/patch').read_text()+'\njs.chmod(0o644)')
s=s.replace("        if shape.startswith('rename'): return base", """        if shape=='renameMissing':
            return base.replace('a99 = 1 in','a99 = a + 1 in').replace('a0 = 1 in','z = 7 in').replace('b0 = a0 in','a0 = 1 in')
        if shape.startswith('rename'): return base""")
s=s.replace("        assert shape=='two'", """        if shape=='fan':
            for pos in [(n//2-1)*j//50 for j in range(1,50)]:
                result=result.replace(f'a{pos} = 1 in',f'a{pos} = b0 + b{pos-1} in')
            assert result.count('= b0 + ')==50
            return result
        assert shape=='two'""")
s=s.replace("if not cell['diag']['ok']:print('DIAGNOSTIC MISMATCH',shape,policy,cell)", "assert cell['diag']['ok'],cell")
(p/'shared37.py').write_text(s)
(p/'shared37.sh').write_text((p/'lean37.sh').read_text().replace('lean37.py','shared37.py').replace('8386','8417'))
