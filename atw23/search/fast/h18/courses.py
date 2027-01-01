# courses.py LIST...: which plans use the same courses, whatever leads of them are rung
import sys; sys.path.insert(0,'h18'); FILES=sys.argv[1:]; sys.argv=['x']
from same import *
import re
def cs(line):
    gs,_,_=parse(line); C=[c for g in gs for c in g[0]]; full=[[(LH[c,0],0) for c in g[0]] for g in gs]
    f=key([sum(full,[])]); return f
seen={}
for n in FILES:
    for k,l in enumerate(open(n)): print(n,k,'course set',seen.setdefault(cs(l),len(seen)+1))
