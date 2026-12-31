"""Count changed paths from each finish tip's merge base, including interfaces."""
from collections import defaultdict
from concurrent.futures import ThreadPoolExecutor
from pathlib import Path
from subprocess import check_output
import os, re

def git(*args):
    return check_output(['git', *args], text=True).splitlines()

base = 'e7f1fdc60b'
groups = {
    'token': 'Token ImplicitQuantification Buffer',
    'values': 'Unicode StringUtil HazelString PhysMemo ObjectTable TypHash TimeUtil Sample',
    'UI': 'AfterLayout BonsaiUtil ColumnMenuListener ContextMenuListener FloatingElement JsUtil Key Menu MenuListener OpenMenu SampleAnchor SampleMenuListener SvgUtil WebUtil',
    'agent': 'API OpenRouter',
    'livelits': 'Ctx LivelitCtx Livelit',
    'views': 'ProjectorBase ProjectorCore ProjectorInit',
    'wiring': 'Util Language Haz3lcore',
    'tests': '',
}
paths = defaultdict(set)
js = r'\b(?:Js_of_ocaml|Js|JsUtil|Dom_html)\b'
web = js + r'|\b(?:Virtual_dom|WebUtil|Vdom|Bonsai|Bonsai_web)\b'
for root in ['src/util', 'src/language', 'src/haz3lcore']:
    files = sorted(Path(root).rglob('*.re'))
    direct, imports = [], []
    for f in files:
        code = re.sub(r'/\*.*?\*/|//[^\n]*', '', f.read_text(), flags=re.S)
        if re.search(js, code):
            direct.append(f.stem)
        if re.search(web, code):
            imports.append(f.stem)
            if 'projectors' in f.parts:
                groups['views'] += ' ' + f.stem
        for group, names in groups.items():
            if f.stem in names.split() or 'CompositionCore' in f.parts and group == 'agent':
                paths[group].add(str(f))
                if f.with_suffix('.rei').exists():
                    paths[group].add(str(f.with_suffix('.rei')))
    print(root, len(files), len(direct), direct, len(imports), imports)
    paths['wiring'].add(root + '/dune')
paths['tests'].update(['test/dune', 'test/haz3ltest.re', 'test/run_node.sh'])

def changes(ref):
    bases = git('merge-base', '--all', base, ref)
    if not bases:
        return ref, None, 0
    files = git('diff', '--no-renames', '--name-only', bases[0], ref)
    return ref, set(files), len(bases)

refs = git('for-each-ref', '--format=%(refname:short)', 'refs/remotes/origin/finish/')
refs = [r for r in refs if r != 'origin/finish/native-core-study']
with ThreadPoolExecutor(int(os.environ.get('STEVEDORE_THREADS', '4'))) as pool:
    rows = list(pool.map(changes, refs))
print('tips, no base, empty, multiple bases', len(rows), sum(s is None for _,s,n in rows),
      sum(s == set() for _,s,n in rows), sum(n>1 for _,s,n in rows))
print('tips changing 1..30 files', sum(bool(s and len(s)<=30) for _,s,n in rows))
paths['all'] = set.union(*paths.values())
for group, files in paths.items():
    affected = [ref for ref,s,n in rows if s and files & s]
    print(group, len(files), len(affected), 'of which <=30 files',
          sum(bool(s and len(s) <= 30 and files & s) for _,s,n in rows))
    for f in sorted(files):
        print(f, sum(f in (s or ()) for _,s,n in rows))
    if group == 'all':
        for ref,s,n in rows:
            if s and files & s:
                print(ref, *sorted(files & s))
