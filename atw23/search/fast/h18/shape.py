# shape.py: for a finished plan, how many leads are rung in each course, and how many different courses each method visits
import sys; sys.path.insert(0,'.')
from plan18 import *
for f in sys.argv[1:]:
    M=[[WHERE[h] for h in l.split()[2:]] for l in open(f)]; c=Counter(x for m in M for x,_ in m)
    print(f,'courses',len(c),'leads rung in each',dict(sorted(Counter(c.values()).items())),'courses visited by a method',dict(Counter(len({x for x,_ in m}) for m in M)))
