"""TRIAL. Reads the lines that TwoNamesTrial wrote: each program once, by its
text. report.py [--cases] FILE..."""
import json, sys, collections
args = sys.argv[1:]
cases = '--cases' in args
bad = 0
# FILE.jsonl, or FILE.0.jsonl, FILE.1.jsonl ... for the shards of one.
import re
groups = collections.OrderedDict()
for path in [a for a in args if a != '--cases']:
    groups.setdefault(re.sub(r'(\.\d+)?\.jsonl$', '', path.split('/')[-1]), []).append(path)
for path, parts in groups.items():
    seen = {}
    for line in (l for part in parts for l in open(part)):
        r = json.loads(line)
        seen.setdefault(r['text'], r)
    rows = list(seen.values())
    warned = [r for r in rows if r['warnings']]
    print(f"{path}: programs {len(rows)}, sites {sum(r['sites'] for r in rows)}, "
          f"named sites {sum(r['named_sites'] for r in rows)}, "
          f"warnings {sum(len(r['warnings']) for r in rows)} in {len(warned)}; "
          f"programs with two names of one type {sum(bool(r['pairs']) for r in rows)}, "
          f"disagreements whatever is expected {sum(len(r['disagree']) for r in rows)} in {sum(bool(r['disagree']) for r in rows)}")
    if not cases:
        for r in [r for r in rows if r['disagree']][:12]: print('   whatever:', r['source'], '|', r['disagree'][0][:160].replace('\n', ' '))
        pairs = collections.Counter(p for r in rows for p in r['pairs'])
        if pairs: print('   pairs:', pairs.most_common(12))
    for r in rows if cases else warned:
        print('  ', r['source'], f"[errors {r['errors']}]")
        for w in r['warnings']:
            print('      ', w['together'], w['first'], '/', w['second'], 'in part' if w['in_part'] else '', '| at', w['at'][:100].replace('\n', ' '))
        name = r['source'].split('/')[-1]
        if name.startswith(('warn-', 'quiet-')) and (name.startswith('warn-') != (len(r['warnings']) == 1) or r['errors']):
            bad += 1; print('       ^^^ NOT AS EXPECTED')
if bad: sys.exit(f'{bad} cases not as expected')
