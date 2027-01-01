# calling.py: the choice of bobs for a set of whole courses which gives most changes of method
import sys,time; sys.path.insert(0,".")
from plan18 import *
def trees(S,rng,n):
    A=[(l,q) for (l,f),q in BOB.items() if f<=S]
    for _ in range(n):
        rng.shuffle(A); par={c:c for c in S}; use=[]; left=len(S)
        def f(x):
            while par[x]!=x: x=par[x]
            return x
        for l,q in A:
            r={f(c) for c in q}
            if len(r)==3:
                a,*b=r
                for x in b: par[x]=a
                use.append((l,q,'---')); left-=2
        if left==1: yield use
def bestcall(t,g,seconds,seed=1):
    rng=random.Random(seed); S=frozenset(c for m in t for c in m); ms=[(0,j,m) for j,m in enumerate(t)]; start=(min(S),0); best=None; t0=time.time(); seen=set(); n=0
    while time.time()-t0<seconds:
        for calls in trees(S,rng,20):
            k=frozenset((l,frozenset(q)) for l,q,_ in calls)
            if k in seen: continue
            seen.add(k); r=ring18(ms,g,calls,start); n+=1
            if not(r and r['round'] and r['leads']==161 and r['work']==1127): continue
            run=1; mx=1; q=[i for i,_ in r['seq']]
            for a,b in zip(q,q[1:]): run=run+1 if a==b else 1; mx=max(mx,run)
            z=(r['changes'],-mx)
            if best is None or z>best[0]: best=(z,calls,r)
    return best,len(seen)
if __name__=='__main__':
    import time
    d=sys.argv[1]; T=[l.split() for l in open(d+'/t1.in')]; W=[tuple(WHERE[h][0] for h in t[2:]) for t in T]; rots=[list(map(int,l.split())) for l in open(d+'/rots.txt')]
    for q in range(2):
        for g in (3,6): b,n=bestcall([W[i] for i in rots[q]],[g]*23,3); print('rotation',q,'group','abcdef'[g-1],'callings tried',n,'best changes, longest run',b[0])
