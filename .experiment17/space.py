import re,sys
samples=[]
for line in sys.stdin:
    if 'MEM17 ' in line:
        current=line.split('MEM17 ')[1].strip()
        samples=[]
        allocated=0
    elif 'HEAP17 ' in line:
        samples.append((int(line.split('HEAP17 ')[1]),allocated))
        allocated=0
        if len(samples)==3:
            (base,_),(initial,first),(end,edits)=samples
            if min(first,edits)<=0:
                raise ValueError('missing allocation counters for '+current)
            print('SPACE17',current,first,initial-base,edits,end-base,flush=True)
    elif samples and len(samples)<3:
        for value in re.findall(r'\ballocated=(\d+)',line):
            allocated+=int(value)
if len(samples)!=3: raise ValueError('missing memory samples')
