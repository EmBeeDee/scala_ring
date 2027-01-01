# courses2.py LIST...: sets of courses, counting a set rung backwards as the same
import sys; sys.path.insert(0,'h18'); FILES=sys.argv[1:]; sys.argv=['x']
from same import *
def two(line):
    gs,_,_=parse(line); ms=methods(gs); rng=random.Random(1); arr=[rng.choice(list(cycles(i))) for _,i,_ in gs]; od=order(gs,arr); f=set(); r=set()
    for i,(n,j,m) in enumerate(ms):
        for l,c in enumerate(m):
            f.add((LH[c,0],0)); w=WHERE[ap(comp(LH[c,l],PL[(od[i]-1)%6+1]),'18' if od[i]>6 else '12').translate(sw)]; r.add((LH[w[0],0],0))
    return len(f),len(r),min(key([f]),key([r]))
seen={}
for n in FILES:
    print(n,[(x,y,seen.setdefault(z,len(seen)+1)) for x,y,z in map(two,open(n))])
