"""TRIAL. Reads the lines that TwoNamesTrial wrote: each program once, by its
text. report.py [--cases] FILE..."""
import json, sys, collections
args = sys.argv[1:]
cases = '--cases' in args
bad = 0
for path in [a for a in args if a != '--cases']:
    seen = {}
    for line in open(path):
        r = json.loads(line)
        seen.setdefault(r['text'], r)
    rows = list(seen.values())
    warned = [r for r in rows if r['warnings']]
    print(f"{path}: programs {len(rows)}, sites {sum(r['sites'] for r in rows)}, "
          f"named sites {sum(r['named_sites'] for r in rows)}, "
          f"warnings {sum(len(r['warnings']) for r in rows)} in {len(warned)}")
    for r in rows if cases else warned:
        print('  ', r['source'], f"[errors {r['errors']}]")
        for w in r['warnings']:
            print('      ', w['together'], w['first'], '/', w['second'], 'in part' if w['in_part'] else '', '| at', w['at'][:100].replace('\n', ' '))
        name = r['source'].split('/')[-1]
        if name.startswith(('warn-', 'quiet-')) and (name.startswith('warn-') != (len(r['warnings']) == 1) or r['errors']):
            bad += 1; print('       ^^^ NOT AS EXPECTED')
if bad: sys.exit(f'{bad} cases not as expected')
