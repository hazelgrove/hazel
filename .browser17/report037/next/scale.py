from pathlib import Path
p=Path('cross')
def write(name,s):
 (p/(name+'.py')).write_text(s)
 (p/(name+'.sh')).write_text((p/'matched.sh').read_text().replace('matched.py',name+'.py'))
for driver in ['diagnostic','lean37']:
 s=(p/(driver+'.py')).read_text()
 s=s.replace("        assert shape=='two'", """        if shape=='fan':
            # 50 sum sites. Each replaces the lhs literal, retaining b(i-1).
            sites=[(n//2-1)*j//50 for j in range(1,51)]
            assert len(set(sites))==50 and sites[0]>1
            for pos in sites[:-1]:
                result=result.replace(f'a{pos} = 1 in',f'a{pos} = b0 + b{pos-1} in')
            assert result.count('= b0 + ')==50
            return result
        assert shape=='two'""")
 s=s.replace('timeout=120000','timeout=300000').replace('timeout=90000','timeout=180000')
 s=s.replace('    p.keyboard.press(\'Control+v\')','    print("PASTE",len(data),flush=True)\n    p.keyboard.press(\'Control+v\')')
 s=s.replace('        s=load_case(p,name)',"""        s=load_case(p,name)""")
 if driver=='diagnostic':
    # Count creation only in a separate pass.
    s=s.replace('profile37=globalThis.__diag37=globalThis.__lane37===1?{steps:0','profile37=globalThis.__diag37=globalThis.__lane37===1?{names:0,steps:0')
    s=s.replace('if(!globalThis.__fast37)return reference37(a);','if(globalThis.__diag37)globalThis.__diag37.names++;if(!globalThis.__fast37)return reference37(a);')
 # Alternate the type twice. Avoid a seven-action replay at the largest size.
 s=s.replace("            for digit in ['2','3','4']:", "            for digit in ([] if os.getenv('SHORT') else ['2','3','4']):")
 s=s.replace("first('1234.5')","first('1.5' if os.getenv('SHORT') else '1234.5')").replace("first('1234')","first('1' if os.getenv('SHORT') else '1234')")
 s=s.replace("for cycle in range(1):","for cycle in range(int(os.getenv('CYCLES','1'))):")
 write('count37' if driver=='diagnostic' else 'scale37',s)
