from build import *
rng=random.Random(1); w=[l.split() for l in open('wc.plan')]; S=frozenset(WHERE[h][0] for l in w for h in l[2:])
print('links',len(BOB),len(SIN)); j=join(S,rng,2000); print('composition 5 joins with singles',j and 2*j[0])
from collections import Counter
def comps(S,sing=True):
    par={c:c for c in S}
    def f(x):
        while par[x]!=x: x=par[x]
        return x
    for (l,q) in list(BOB)+(list(SIN) if sing else []):
        if q<=S:
            q=list(q)
            for c in q[1:]: par[f(c)]=f(q[0])
    return Counter(f(c) for c in S)
res=Counter(); rows=[]
for i,line in enumerate(open('plans.txt')):
    f=line.split(); S=frozenset(c for x in f[4:7] for c in x.split(',')); cs=comps(S); k=(f[3],len(cs)); res[k]+=1
    if len(cs)==1: rows.append((float(f[0]),int(f[1]),f[3],i))
print(sorted(res.items())[:30]); rows.sort(reverse=True); print(len(rows),rows[:12])
by={}
for r in rows: by.setdefault((r[2],r[1]),r[0])
print(by)
