# mk56.py KIND SMAX MOST DIR: table input, plan and joining calls for the most musical plan of this shape
import sys,json; sys.path.insert(0,'.')
from big import *
kind,smax,most,d=sys.argv[1],int(sys.argv[2]),int(sys.argv[3]),sys.argv[4]; rng=random.Random(4)
for line in sorted((l for l in open('plans56.txt') if l.split()[3]==kind),key=lambda l:-float(l.split()[0])):
    f=line.split()
    if int(f[1])>smax: continue
    bl=[frozenset(x.split(',')) for x in f[4:7]]; S=frozenset().union(*bl); T=[tiling(b,rng,most,20) for b in bl]
    if not all(T): continue
    j=join56(S,rng,4000)
    if not j or 2*j[0]>smax: continue
    P=[[p for p in placements(b) if max(Counter(p).values())<=most] for b in bl]; n=Counter(k for k,_,_ in j[1]); print(f[0],3*n['-'],'bobs',2*n['s'],'+',2*n['x'],'singles, placements',[len(p) for p in P])
    ms=[m for t in T for m in t]; gs=None
    for _ in range(20):
        gs=groups(ms,rng)
        if gs: break
        T=[tiling(b,rng,most,20) for b in bl]; ms=[m for t in T for m in t]
    print('groups',gs)
    if not gs: continue
    json.dump([[k,l,list(q)] for k,l,q in j[1]],open(d+'/calls.json','w'))
    with open(d+'/any.plan','w') as o:
        for i,m in enumerate(ms): o.write('%s %d %s\n'%(chr(65+i),gs[i],' '.join(LH[c,l] for l,c in enumerate(m))))
    with open(d+'/table.in','w') as o:
        for b in range(3):
            for p in P[b]:
                for g in range(1,7): o.write('%d %d %s\n'%(b,g,' '.join(LH[c,l] for l,c in enumerate(p))))
    break
