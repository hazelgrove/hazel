"""Locate cached Dune quick-suite reports by their target, never run cached code."""
from pathlib import Path
import re, os, xml.etree.ElementTree as ET

cache = Path.home()/'.cache/dune'
reports = []
for m in (cache/'meta/v5').glob('*/*'):
    try:
        if m.stat().st_size > 1000000:
            continue
        data = m.read_bytes()
        if b"junit_tests_quick.xml" not in data:
            continue
        for h in re.findall(rb"junit_tests_quick.xml32:([0-9a-f]{32})", data):
            digest = h.decode()
            f = cache/'files/v4'/digest[:2]/digest
            if f.exists():
                reports.append((m.stat().st_mtime, f))
    except FileNotFoundError:
        continue

print(len(reports),'cached candidates')
for _, f in sorted(reports,reverse=True)[:3]:
    root = ET.parse(f).getroot()
    cases = [x for x in root.iter('testcase') if x.find('skipped') is None]
    print(f.name,root.attrib,len(cases),cases[0].attrib)
    groups = {}
    for x in cases:
        k = x.get('classname','')
        n, t = groups.get(k,(0,0))
        groups[k] = n+1, t+float(x.get('time','0'))
    print('total',sum(t for _,t in groups.values()))
    for k,nt in groups.items():
        if re.search('token|menhir|parse|unicode|stringutil', k,re.I):
            print(k,nt)
