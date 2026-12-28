from pathlib import Path
p=Path('cross')
s=(p/'shared37.py').read_text().replace('8417','8419')
s=s.replace('js.chmod(0o644)',Path('replay37/patch').read_text()+'\njs.chmod(0o644)')
a=s.index("     suffix=")
s=s[:a]+"     suffix='-Stable'\n"+s[s.index('     policies=',a):]
s=s.replace("        text=small(n)", """        if shape=='bodies':
            top=round(n*74/550)
            spans=[1+(j%7==0)*4 for j in range(1,top)]
            remaining=n-top
            counts=[sum(spans[:j])*remaining//sum(spans) for j in range(top)]
            lines=['let a0 = 1 in']
            for j in range(1,top):
                size=counts[j]-counts[j-1]
                val='a0 + 1' if j==top-1 else '1'
                body=''.join(f'let u{k} = '+(val if k==0 else f'u{k-1}')+' in ' for k in range(size))
                lines.append(f'let a{j} = ('+body+f'u{size-1}) in')
            result=chr(10).join(lines+[f'a{top-1} + 5'])
            assert result.count('let ')==n
            return result
        text=small(n)""")
s=s.replace('        initial=p.evaluate(', '        p.evaluate("window.__saved37=[window.__latest37];void 0")\n        initial=p.evaluate(')
s=s.replace('            r=step(p,kind,keys)', '''            r=step(p,kind,keys)
            p.evaluate("window.__saved37.push(window.__latest37)")''')
s=s.replace('        return dict(shape=shape,level=level,initial=initial', '''        print("CAPTURED",shape,len(rows)+1)
        replay=p.evaluate("n=>window.__replay37(n)",int(os.environ.get("REPEATS","2")))
        print("REPLAY",shape,[(v['method'],[a['bodies'] for a in v['actions']]) for v in replay if v['audit']])
        return dict(replay=replay,shape=shape,level=level,initial=initial''')
s=s.replace("            for digit in ['2','3','4']:", "            for digit in ['2']:")
s=s.replace("first('1234.5')","first('12.5')").replace("first('1234')","first('12')")
s=s.replace('timeout=120000','timeout=300000')
s=s.replace("assert len(initial['nested'])>=2","assert initial['cells'][-1]['hidden']==0").replace("assert [c['pass'] for c in r['nested']]==[1,2]","assert r['cells'][-1]['hidden']==0").replace('globalThis.__parsed37.term[1][2]','l[1][2]')
(p/'replay37.py').write_text(s)
(p/'replay37.sh').write_text((p/'shared37.sh').read_text().replace('shared37.py','replay37.py').replace('8417','8419'))
