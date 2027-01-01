"""Collect process costs and sums of test bodies separately from stats.py."""
import csv
import json
import os
import sys
from pathlib import Path

tmp = Path(os.environ['TMPDIR'])
families = {title: group for group, title, size in
            csv.reader((tmp/'manifest.tsv').open(), delimiter='\t')}

def summarize(batch):
    totals = {}
    for path in sorted(batch.glob('*/total.json')):
        name = path.parent.name
        run = json.loads(path.read_text())
        totals[name, 'process'] = [0, run['cpu'], run['wall']]
    for row in csv.DictReader((batch/'groups.tsv').open(), delimiter='\t'):
        group = row['suite']
        values = [int(row['cases']), float(row['cpu']), float(row['wall'])]
        values += [int(row[f]) for f in 'nodes typeVisits transitions editorWork tiles pieces'.split()]
        targets = ['bodies'] if group == '*' else [families.get(group, 'other')]
        if group in families:
            targets.append('cut')
        for family in targets:
            acc = totals.setdefault((row['run'], family), [0]*len(values))
            for i, v in enumerate(values):
                acc[i] += v
    with (batch/'summary.tsv').open('w') as out:
        print('run\tgroup\tcases\tcpu\twall\tnodes\ttypeVisits\ttransitions\teditorWork\ttiles\tpieces',file=out)
        for (run, family), values in sorted(totals.items()):
            if family == 'process':
                values[0] = totals[run, 'bodies'][0]
            print(run, family, *values, sep='\t', file=out)

for name in sys.argv[1:]:
    summarize(tmp/name)
