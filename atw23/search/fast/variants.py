import sys; sys.path.insert(0,'.')
from build import *
K=int(sys.argv[1]); rng=random.Random(int(sys.argv[2])); w5=[l.split() for l in open('wc.plan')]; at={}
bl=[[WHERE[h][0] for l in w5[a:b] for h in l[2:]] for a,b in ((0,9),(9,16),(16,23))]; bl=[frozenset(b) for b in bl]; S5=frozenset().union(*bl)
P9=placements(bl[0]); print('ways for a method to fit in the nine',len(P9),Counter(max(Counter(p).values()) for p in P9),'in each seven',[len(placements(b)) for b in bl[1:]])
calls=join(S5,rng,3000,20); print('calls',2*calls[0],3*(len(calls[1])-calls[0])); shapes=Counter(); k=0; t0=time.time()
while k<K and time.time()-t0<50:
    ts=[tiling(b,rng,2) for b in bl]; ms=[m for t in ts for m in t]; gs=groups(ms,rng)
    if not gs: continue
    seq=ring(ms,gs,calls[1],(sorted(S5)[0],0)); assert seq and len(seq)==161
    shape=tuple(sorted(len(set(m)) for m in ts[0])); shapes[shape]+=1
    open('v/%s%d.txt'%(sys.argv[3],k),'w').write(text(ms,gs,seq)+'\n'); chg=sum(a[0]!=b[0] for a,b in zip(seq,seq[1:]))
    print(k,'groups',''.join(sorted('abcdef'[g-1] for g in gs)),'distinct courses in nine',shape,'changes',chg); k+=1
