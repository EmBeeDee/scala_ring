# Can any method of the saved bobs-only plan have an 8ths place lead end without repeating a lead end?
import sys; sys.path.insert(0,'.')
from ringbobs import *
def clash(plan):
    T=[l.split() for l in open(plan)]; hs=[t[2:] for t in T]; gs=[int(t[1]) for t in T]
    nat=[[comp(h,PL[g]) for h in H] for H,g in zip(hs,gs)]
    ends=[[ap(x,'12') for x in N] for N in nat]; owner={e:i for i,E in enumerate(ends) for e in E}
    heads={h for H in hs for h in H}
    out=[]
    for i,N in enumerate(nat):
        e8=[ap(x,'18') for x in N]; hit=Counter(chr(65+owner[e]) for e in e8 if e in owner and owner[e]!=i); own=sum(e in owner and owner[e]==i for e in e8); out.append((chr(65+i),dict(hit),own,sum(e in heads for e in e8)))
    return out
for p in sys.argv[1:]:
    print('==',p)
    for r in clash(p): print('  ',r[0],'repeats lead ends of',r[1] or 'none','(own',r[2],', heads',r[3],')')
