import sys; sys.path.insert(0,'.')
from build import *
ORD=[l.split()[0] for l in open('cmusic.txt')]; un=lambda m:frozenset(ORD[i] for i in range(60) if m>>i&1)
SIX={(l,frozenset(q)):q for c in ALL for l in range(7) for q in [cyc(c,l,'16',5)] if q}; print('6ths place bobs at positions',sorted({l for l,_ in SIX}),' 4ths at',sorted({l for l,_ in BOB}))
rng=random.Random(1)
def blocks(S,calls):
    to={}
    for k,l,q in calls:
        for i,c in enumerate(q): to[c,l]=q[(i+1)%len(q)]
    seen=set(); n=0
    for c in S:
        if (c,0) in seen: continue
        n+=1; x=(c,0)
        while x not in seen: seen.add(x); l=(x[1]+1)%7; x=(to.get((x[0],l),x[0]),l)
    return n
def exact(S):
    """All ways to join every course with calls that each link separate parts, by exhaustive search"""
    E=[('-',l,q) for (l,f),q in BOB.items() if f<=S]+[('x',l,q) for (l,f),q in SIX.items() if f<=S]; sols=[]; nodes=0
    def go(i,par,use,ch,left):
        nonlocal nodes; nodes+=1
        if left==1: sols.append(ch); return
        if i==len(E) or len(sols)>=2000 or left-1>sum(len(q)-1 for _,_,q in E[i:]): return
        k,l,q=E[i]; r=[par[c] for c in q]
        if len(set(r))==len(r) and not any((c,l) in use for c in q): go(i+1,{c:(r[0] if p in r else p) for c,p in par.items()},use|{(c,l) for c in q},ch+[E[i]],left-len(q)+1)
        go(i+1,par,use,ch,left)
    go(0,{c:c for c in S},frozenset(),[],len(S)); return sols,len(E),nodes
if __name__=='__main__':
    for line in open('linked.txt'):
        f=line.split(); bl=[un(int(x)) for x in f[4:7]]; S=frozenset().union(*bl); sols,e,n=exact(S)
        most=[min((max(Counter(p).values()) for p in placements(b)),default=9) for b in bl]
        print('+'.join(f[1:4]),'course set music',round(score(S)[0],1),score(S)[1:],'usable calls',e,'callings',len(sols),Counter((sum(k=='-' for k,_,_ in s),sum(k=='x' for k,_,_ in s)) for s in sols),'one block',{blocks(S,s) for s in sols},'placements',[len(placements(b)) for b in bl],flush=True)
