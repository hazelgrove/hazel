"""Write identical byte inputs for OCaml, Node and Wasm. No host random in the timed loop."""
from pathlib import Path
import os, random, json, re, struct, sys

root = Path(os.environ['TMPDIR'])/'samples'
root.mkdir(exist_ok=True)
n = int(sys.argv[1])
rng = random.Random(2320)

def write(name, rows):
    with (root/name).open('w') as f:
        for row in rows:
            print(*row, sep='\t', file=f)

def programs():
    for f in sorted(Path('hazel-programs').rglob('*.hz')):
        yield str(f), f.read_bytes().hex()
    for f in sorted(Path('hazel-programs/tutorial').glob('*.hzt')):
        for match in re.finditer(r'^@(code|solution|test)\n(.*?)(?=^@\w+\n|\Z)', f.read_text(), re.M|re.S):
            yield str(f)+'#'+match[1], match[2].encode().hex()

def tokens():
    chars = Path('test/Test_RoundtripFuzz.re').read_text().split('let chars = [|')[1].split('|]')[0]
    alphabet = [json.loads(s.strip().rstrip(',')) for s in chars.splitlines() if s.strip()]
    alphabet += list(" \r\n\t0_.'A$^#`\\¿⧖∈≠≮≯⊆éλǅß😀🏿日\u0301\u200d\u00a0\ufeff\u0e33\u0eb3\u200c")
    for s in ['true\n','1\n','_\n','free','notfree',')::','a\n)::','1...','^é','A.λ','$.','👨‍👩‍👧','é','a\x00b']:
        yield 'edge', s.encode().hex()
    for i in range(n * 5):
        s = ''.join(rng.choices(alphabet, k=rng.randrange(13)))
        if i%5 == 0:
            u = rng.randrange(0x110000)
            if not 0xd800 <= u <= 0xdfff:
                s = chr(u) + s[:1]
        yield 'random', s.encode().hex()

def number():
    x = rng.getrandbits(rng.randint(1, 1100)) or 1
    return x if rng.getrandbits(1) else -x

def floats():
    for s in ['nan','inf','-inf','-0','0','1','-1','0.5','-0.5','0.49999999999999994',
              '0.125','5e-324','1.7976931348623157e308','1e309','-1e-500','1.0000000000000002']:
        yield struct.pack('>d',float(s)).hex(), s
    for _ in range(n):
        short = f'{rng.randint(-999999,999999)}e{rng.randint(-30,30)}'
        yield ('%016x'%rng.getrandbits(64) if rng.getrandbits(1)
               else struct.pack('>d',float(short)).hex()), short

def expressions():
    # Literal text, assertions, lookbehind, captures, invalid syntax, legacy retry.
    patterns = ['a','hazel','😀','é','🇺🇸','a.b','^.$','.', '^', '$', '', 'a*','a+?', '(a)(b)',
                '(?<x>a)\\k<x>', '(a)\\1', '(?:ab|x)+','(?=b)','(?!a).','(?<=a)b','(?<!x)b',
                r'\w+',r'\d+',r'\s+', r'\p{L}+',r'\p{Lu}',r'\p{Emoji}',r'\p{Grapheme_Extend}',
                r'\p{Script=Greek}',r'\u{1F600}',r'\-',r'\q','{','[','(','a{2,1}','[a-z]+','[^x]']
    subjects = ['','a','aab','abx','baab','hazel','😀a😀','éa','🇺🇸b','👩‍👧xb','\r\n','\xa0-1','{q','éΣλǅ','a.b']
    patterns += ['quiz.*','^a','#[0-9]+',' *-- *','  +']
    subjects += ['quiz😀\u2028abc','#123 -- x  y','apple']
    for pat in patterns:
        for s in subjects:
            for start in [0,1,3]:
                yield pat.encode().hex(), s.encode().hex(), start

write('programs',programs())
write('tokens',tokens())
write('big', [(-7,3),(7,-3),(-7,-3),(1,0),(2147483648,1), (1<<61,-(1<<70))] +
      [(number(),number()) for _ in range(n)])
write('float',floats())
write('math',[(repr(rng.uniform(-r,r)),) for _ in range(n//2) for r in [1,700]])
write('read',[(s.encode().hex(),) for s in ['','-','+','_','1_','1__0','_1','0x','0o77','0b11','+0xff',
     '1e2','0xff_ff','00',' 5','3 ','0x1p3','nan','inf','0x80000000','2147483648','-2147483649',
     '4611686018427387904','9223372036854775807']])
write('open',expressions())
