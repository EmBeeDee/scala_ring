# inv.py: are there counting rules, modulo small primes, which every method with all the work obeys but which sets of whole courses may break?
import random
P=[list(map(int,l.split())) for l in open('../chk/placements.txt')]; P=[p for p in P if max(p.count(c) for c in p)<=3]; rng=random.Random(1); rng.shuffle(P); print(len(P),'ways')
def rank(p,rows):
    piv={}
    for v in rows:
        v=dict(v)
        while v:
            k=min(v)
            if k not in piv: break
            f=v[k]
            for a,b in piv[k].items():
                z=(v.get(a,0)-f*b)%p
                if z: v[a]=z
                else: v.pop(a,None)
        if v:
            k=min(v); i=pow(v[k],-1,p); piv[k]={a:b*i%p for a,b in v.items()}
    return piv
def red(p,piv,v):
    v=dict(v)
    for k in sorted(piv):
        if k in v:
            f=v[k]
            for a,b in piv[k].items():
                z=(v.get(a,0)-f*b)%p
                if z: v[a]=z
                else: v.pop(a,None)
    return v
rows=[{c*7+l:1 for l,c in enumerate(p)} for p in P[:2600]]
known=int(open('big-plans.txt').readline().split()[1])
for p in (2,3,5,7,11,10007):
    piv=rank(p,rows); extra=sum(bool(red(p,piv,{c*7+l:1 for l,c in enumerate(q)})) for q in P[2600:2900]); n=0
    def ok(s): return not red(p,piv,{c*7+l:1 for c in s for l in range(7)})
    for _ in range(300): n+=ok(rng.sample(range(60),23))
    print('modulo',p,'rank',len(piv),'| other ways outside',extra,'| known plan passes',ok([c for c in range(60) if known>>c&1]),'| random sets of 23 which pass',n,'of 300',flush=True)
