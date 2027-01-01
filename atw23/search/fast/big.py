# big.py RANK KINDS SMAX OUT: table of placements for the most musical plan which may use 1256 singles
import sys; sys.path.insert(0,'.')
from build import *
SIX={(l,frozenset(q)):q for c in ALL for l in range(7) for q in [cyc(c,l,'1256',2)] if q}
def join56(S,rng,tries=4000):
    A=[('-',l,q) for (l,f),q in BOB.items() if f<=S]; X=[('x',l,q) for (l,f),q in SIX.items() if f<=S]; Z=[('s',l,q) for (l,f),q in SIN.items() if f<=S]; best=None
    for _ in range(tries):
        par={c:c for c in S}
        def f(x):
            while par[x]!=x: x=par[x]
            return x
        use=set(); calls=[]; n=len(S); ns=0; b=A; Z=[z for z in Z if z[0]=='s']+X; rng.shuffle(b); rng.shuffle(Z)
        for k,l,q in b+Z:
            if len({f(c) for c in q})==len(q) and not any((c,l) in use for c in q):
                for c in q: use.add((c,l))
                a=f(q[0])
                for c in q[1:]: par[f(c)]=a
                calls.append((k,l,q)); n-=len(q)-1; ns+=k!='-'
        if n==1 and (best is None or ns<best[0]): best=(ns,calls)
    return best
if __name__=='__main__':
    smax=int(sys.argv[1]); skip=int(sys.argv[2]); rng=random.Random(5); seen=0; dud=Counter()
    for line in sorted(open('plans56.txt'),key=lambda l:-float(l.split()[0])):
        f=line.split()
        if int(f[1])>smax or len(sys.argv)>3 and f[3]!=sys.argv[3]: continue
        bl=[frozenset(x.split(',')) for x in f[4:7]]; S=frozenset().union(*bl); P=[[p for p in placements(b) if max(Counter(p).values())<=2] for b in bl]
        T=[tiling(b,rng,2) for b in bl]
        if not all(T): dud[f[3]]+=1; continue
        j=join56(S,rng)
        if not j: print(f[0],f[1],'not joined'); continue
        n=Counter(k for k,_,_ in j[1]); print(f[0],f[1],'joined with',2*n['s'],'singles',3*n['-'],'bobs',2*n['x'],'1256 singles; placements',[len(p) for p in P])
        if seen==skip:
            with open('table56.in','w') as o:
                for b,p in ((b,p) for b in range(3) for p in P[b]):
                    for g in range(1,7): o.write('%d %d %s\n'%(b,g,' '.join(LH[c,l] for l,c in enumerate(p))))
            break
        seen+=1
    print('no sharing-out with at most two leads a course:',dict(dud))
