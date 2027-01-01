import sys,json,os; sys.path.insert(0,'.')
from build import *
ORD=[l.split()[0] for l in open('cmusic.txt')]
def groupsN(ms,rng,tries=80,most=6,ban=None):
    """Lead head groups which bring every course, whole or part, round as one block"""
    at={(c,l):i for i,m in enumerate(ms) for l,c in enumerate(m)}; size=Counter(c for m in ms for c in m); cs=set(size)
    for _ in range(tries):
        nodes=0
        def go(ch,to):
            nonlocal nodes; nodes+=1
            if nodes>4000: return None
            if len(ch)==len(ms):
                for c in cs:
                    s=l=next(l for l in range(7) if (c,l) in at); n=0
                    while True:
                        l=(l+ch[at[c,l]])%7; n+=1
                        if l==s: break
                    if n!=size[c]: return None
                return ch
            best=None
            for i in range(len(ms)):
                if i in ch: continue
                o=[g for g in range(1,7) if all((c,(l+g)%7) in at and (c,(l+g)%7) not in to for l,c in enumerate(ms[i])) and sum(x==g for x in ch.values())<most]
                if best is None or len(o)<len(best[1]) or (len(o)==len(best[1]) and rng.random()<.4): best=(i,o)
                if not o: return None
            i,o=best; rng.shuffle(o)
            for g in o:
                r=go({**ch,i:g},to|{(c,(l+g)%7) for l,c in enumerate(ms[i])})
                if r: return r
            return None
        r=go({},frozenset())
        if r: return [r[i] for i in range(len(ms))]
    return None
def ringm(ms,gs,calls,start):
    at={(c,l):i for i,m in enumerate(ms) for l,c in enumerate(m)}; into={}
    for l,q,k in calls:
        for i,c in enumerate(q): into[c,l]=(k[i],q[(i+1)%len(q)])
    x=start; out=[]
    while True:
        i=at[x]; l=(x[1]+gs[i])%7; k,c=into.get((x[0],l),('',x[0])); out.append((i,k)); x=(c,l)
        if x==start or len(out)>200: break
    return out
def check(ms,gs,seq,start):
    """Rings the lead heads from the calling alone and counts what is rung"""
    x=LH[start]; first=x; heads=[]; work=set()
    for i,k in seq:
        heads.append(x); work|={(i,b,x.index(b)) for b in x[1:]}; x=ap(ap(comp(x,PL[gs[i]]),'12'),{'-':'14','s':'1234','':'12'}[k])
    return x==first,len(set(heads)),len(work),len({i for i,_ in seq}),sum('78' in (h+h) or True for h in heads)
def load(line):
    f=line.split(' # '); ms=[]; blocks=[]
    for b in f[0].split(' | ')[1:]:
        w=b.split(); q=[tuple(ORD[int(x)] for x in p.split(',')) for p in w[1:]]; blocks.append(([ORD[i] for i in range(60) if int(w[0])>>i&1],q))
    calls=[(int(x.split(':')[0]),[ORD[int(c)] for c in x.split(':')[1].split(',')],'---') for x in f[1].split()]
    return blocks,calls
if __name__=='__main__':
    rng=random.Random(3)
    for n,line in enumerate(open(sys.argv[1])):
        blocks,calls=load(line); ms=[]
        for cs,q in blocks: ms+= q if q else tiling(frozenset(cs),rng,4)
        S={c for m in ms for c in m}; gs=groupsN(ms,rng); print(n,len(ms),'methods',len(S),'courses, sizes',sorted(Counter(Counter(c for m in ms for c in m).values()).items()),'music of courses',round(score(S)[0],1),score(S)[1:],end=' ')
        if not gs: print('no groups'); continue
        o={(l,frozenset(q)):q for (l,q0),q in BOB.items() for q0 in [0]}; calls=[(l,BOB[l,frozenset(q)],k) for l,q,k in calls]; st=(sorted(S)[0],next(l for l in range(7) if any(m[l]==sorted(S)[0] for m in ms))); seq=ringm(ms,gs,calls,st)
        print('| rung: comes round, different leads, pieces of work, methods =',check(ms,gs,seq,st)[:4],'leads',len(seq),'bobs',sum(k=='-' for _,k in seq),'singles',sum(k=='s' for _,k in seq),'changes',sum(a[0]!=b[0] for a,b in zip(seq,seq[1:])),'groups',''.join(sorted('abcdef'[g-1] for g in gs)))
        if len(sys.argv)>2 and len(seq)==161: print('   ',text(ms,gs,seq))
