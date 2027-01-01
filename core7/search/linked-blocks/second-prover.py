import os,sys; HERE=os.path.dirname(os.path.abspath(__file__)); TOP=os.path.dirname(os.path.dirname(HERE)); sys.path[:0]=[HERE,os.path.join(TOP,'tools')]
import re,sys
from itertools import product
# method half-leads and lead ends typed as cross / places; rows held as tuples of bells, nothing shared with prover.py
SRC={'Bristol':('B','x58x14.58x58.36.14x14.58x14x18',18),'Cambridge':('C','x38x14x1258x36x14x58x16x78',12),'Cornwall':('O','x56x14x56x38x14x58x14x58',18),'Superlative':('S','x36x14x58x36x14x58x36x78',12),'Yorkshire':('Y','x38x14x58x16x12x38x14x78',12),'Lessness':('E','x38x14x56x16x12x58x14x58',12),'London':('L','38x38.14x12x38.14x14.58.16x16.58',12)}
def change(row,pl):
    r=list(row); i=0
    while i<8:
        if (i+1) in pl: i+=1
        else: r[i],r[i+1]=r[i+1],r[i]; i+=2
    return tuple(r)
places=lambda s:[() if t=='x' else tuple(map(int,t)) for t in re.findall(r'x|\d+',s)]
def ring(t):
    row=tuple(range(1,9)); seen=[row]; work=set(); i=0; t=re.sub(r"[^BCESYLO'-]",'',t); by={v[0]:(places(v[1]),v[2]) for v in SRC.values()}; leads=0
    while i<len(t):
        half,le=by[t[i]]; c=t[i+1] if t[i+1:i+2] in ("'","-") and t[i+1:i+2] else ''; leads+=1
        for p,b in enumerate(row,1):
            if b>1: work.add((t[i],b,p))
        for pl in half+half[-2::-1]: row=change(row,pl); seen.append(row)
        end={'':(1,2) if le==12 else (1,8),'-':(1,4),"'":(1,2,3,4)}[c]; row=change(row,end); seen.append(row); i+=1+bool(c)
    assert row==tuple(range(1,9)),'does not come round'; seen.pop(); return leads,len(seen),len(set(seen)),len(work)
for l in open(sys.argv[1]): print(ring(l.split(' : ')[-1]))
