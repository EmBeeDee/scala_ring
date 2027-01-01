# same.py LIST...: which plans are one another started elsewhere, or rung backwards
import sys; sys.path.insert(0,'.')
from plan18 import *
sw=str.maketrans('78','87')
def inv(p): return {b:a for a,b in p.items()}
def key(parts):
    best=None
    for g in {c for q in parts for c,_ in q}:
        m={b:a for a,b in zip('12345678',g)}
        k=tuple(sorted(tuple(sorted((''.join(m[b] for b in c),l) for c,l in q)) for q in parts))
        if best is None or k<best: best=k
    return best
def forms(line):
    gs,calls,t=parse(line); ms=methods(gs); rng=random.Random(1); arr=[rng.choice(list(cycles(i))) for _,i,_ in gs]; od=order(gs,arr)
    f=[[] for _ in gs]; r=[[] for _ in gs]
    for i,(n,j,m) in enumerate(ms):
        for l,c in enumerate(m):
            x=LH[c,l]; f[n].append((LH[c,0],l)); e=ap(comp(x,PL[(od[i]-1)%6+1]),'18' if od[i]>6 else '12').translate(sw); w=WHERE[e]; r[n].append((LH[w[0],0],w[1]))
    return key(f),key(r),t,[len(i) for _,i,_ in gs]
out=[(a,k,*forms(l)) for a in sys.argv[1:] for k,l in enumerate(open(a))]; seen={}
for a,k,f,b,t,z in out:
    q=min(f,b); print(a,k,t.split()[0],z,'plan',seen.setdefault(q,len(seen)+1),'forwards' if q==f else 'backwards','own reverse' if f==b else '')
