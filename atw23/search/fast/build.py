# build.py N SINGLESMAX KIND OUTDIR [seed]: turns the most musical block combinations into complete plans
import sys,random,re,os,time
from itertools import permutations
from collections import Counter,defaultdict
def sgn(c): return sum(c[i]>c[j] for i in range(5) for j in range(i+1,5))%2
base=sgn('53246'); ALL=[''.join(p) for p in permutations('23456')]; POS=[c for c in ALL if sgn(c)==base]
R='12345678'
def ap(r,pl):
    r=list(r); i=1
    while i<=8:
        if str(i) in pl: i+=1
        else: r[i-1],r[i]=r[i],r[i-1]; i+=2
    return ''.join(r)
def comp(a,p): return ''.join(a[int(c)-1] for c in p)
H='13527486'; PL=[R]
for _ in range(6): PL.append(comp(PL[-1],H))
def head(co): r=dict(zip((5,3,2,4,6),co)); r.update({1:'1',7:'7',8:'8'}); return ''.join(r[i] for i in range(1,9))
LH={(c,l):comp(head(c),PL[l]) for c in ALL for l in range(7)}; WHERE={v:k for k,v in LH.items()}
def called(c,l,pn):
    x=WHERE.get(ap(ap(LH[c,l],'12'),pn)); return x[0] if x and x[1]==l else None
def cyc(c,l,pn,n):
    o=[c]
    for _ in range(n-1):
        x=called(o[-1],l,pn)
        if x is None: return None
        o.append(x)
    return tuple(o) if called(o[-1],l,pn)==c and len(set(o))==n else None
BOB={(l,frozenset(q)):q for c in ALL for l in range(7) for q in [cyc(c,l,'14',3)] if q}; SIN={(l,frozenset(q)):q for c in ALL for l in range(7) for q in [cyc(c,l,'1234',2)] if q}
def sets():
    out=[]; pos={c:[('78'+c).index(b) for b in '23456'] for c in POS}
    def go(l,ch,used):
        if l==7: out.append(tuple(ch)); return
        for c in POS:
            k=[(i,(p+l)%7) for i,p in enumerate(pos[c])]
            if all(x not in used for x in k): go(l+1,ch+[c],used|set(k))
    c='53246'; go(1,[c],{(i,p%7) for i,p in enumerate(pos[c])}); return out
CS=[s for s in sets() if len(set(s))>1]
def rel(s,by):
    m=dict(zip('53246',by)); return tuple(''.join(m[b] for b in c) for c in s)
def placements(S): return [p for by in S for s in CS for p in [rel(s,by)] if all(c in S for c in p)]
def tiling(S,rng,maxsame,tries=40):
    P=[p for p in placements(S) if max(Counter(p).values())<=maxsame]; by=defaultdict(list)
    for i,p in enumerate(P):
        for l,c in enumerate(p): by[c,l].append(i)
    cells=[(c,l) for c in S for l in range(7)]
    for _ in range(tries):
        nodes=0
        def go(ch,used):
            nonlocal nodes; nodes+=1
            if nodes>400: return None
            if len(used)==len(cells): return ch
            best=None
            for x in cells:
                if x in used: continue
                o=[i for i in by[x] if not any((c,l) in used for l,c in enumerate(P[i]))]
                if best is None or len(o)<len(best): best=o
                if not o: return None
            rng.shuffle(best)
            for i in best:
                r=go(ch+[P[i]],used|{(c,l) for l,c in enumerate(P[i])})
                if r: return r
            return None
        r=go([],frozenset())
        if r: return r
    return None
def groups(ms,rng,tries=60):
    """Lead head group orders so that every course is one round block"""
    at={(c,l):i for i,m in enumerate(ms) for l,c in enumerate(m)}; cs={c for m in ms for c in m}
    for _ in range(tries):
        nodes=0
        def go(ch,to):
            nonlocal nodes; nodes+=1
            if nodes>3000: return None
            if len(ch)==len(ms):
                for c in cs:
                    l=0; n=0
                    while True:
                        l=(l+ch[at[c,l]])%7; n+=1
                        if l==0: break
                    if n!=7: return None
                return ch
            best=None
            for i in range(len(ms)):
                if i in ch: continue
                o=[g for g in range(1,7) if not any((c,(l+g)%7) in to for l,c in enumerate(ms[i])) and sum(x==g for x in ch.values())<6]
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
def join(S,rng,tries=1500,goal=0):
    B=[(l,q) for (l,f),q in BOB.items() if f<=S]; Z=[(l,q) for (l,f),q in SIN.items() if f<=S]; best=None
    for _ in range(tries):
        par={c:c for c in S}
        def f(x):
            while par[x]!=x: x=par[x]
            return x
        use=set(); calls=[]; n=len(S)
        rng.shuffle(B); rng.shuffle(Z); ns=0
        for L,k in ((B,'-'),(Z,'s')):
            for l,q in L:
                if len({f(c) for c in q})==len(q) and not any((c,l) in use for c in q):
                    for c in q: use.add((c,l))
                    a=f(q[0])
                    for c in q[1:]: par[f(c)]=a
                    calls.append((k,l,q)); n-=len(q)-1; ns+=k=='s'
        if n==1 and (best is None or ns<best[0]): best=(ns,calls)
        if best and 2*best[0]<=goal: break
    return best
def ring(ms,gs,calls,start):
    at={(c,l):i for i,m in enumerate(ms) for l,c in enumerate(m)}; into={}
    for k,l,q in calls:
        for i,c in enumerate(q): into[c,l]=(k,q[(i+1)%len(q)])
    x=start; out=[]
    while True:
        i=at[x]; l=(x[1]+gs[i])%7; k,c=into.get((x[0],l),('',x[0])); out.append((i,k)); x=(c,l)
        if x==start: break
        if len(out)>200: return None
    return out
def text(ms,gs,seq):
    name=lambda i:chr(65+i); return ''.join(name(i)+'abcdef'[gs[i]-1] for i in range(len(ms)))+' '+''.join(name(i)+k for i,k in seq)
CM={}
for l in open('cmusic.txt'):
    c,a,b=l.split(); CM[c]=(float(a),float(b))
def score(S):
    best=(0,None,None)
    for x in S:
        m=dict(zip(x,'53246'))
        for d in (0,1):
            v=sum(CM[''.join(m[b] for b in c)][d] for c in S)
            if v>best[0]: best=(v,x,'fb'[d])
    return best
if __name__=='__main__':
    N,smax,kind,out=int(sys.argv[1]),int(sys.argv[2]),sys.argv[3],sys.argv[4]; rng=random.Random(int(sys.argv[5]) if len(sys.argv)>5 else 1); os.makedirs(out,exist_ok=True)
    w=[l.split() for l in open('wc.plan')]; print('composition 5 course set scores',score({WHERE[h][0] for l in w for h in l[2:]})[0])
    done=0; seen=0; t0=time.time(); why=Counter()
    for line in open('plans.txt'):
        f=line.split(); v,s,k=float(f[0]),int(f[1]),f[3]
        if kind!='any' and k!=kind or s>smax: continue
        seen+=1; bl=[frozenset(x.split(',')) for x in f[4:7]]; S=frozenset().union(*bl); j=join(S,rng,300,s)
        if not j: why['no join']+=1; continue
        if 2*j[0]>smax: why['singles']+=1; continue
        ok=None
        for _ in range(4):
            ts=[tiling(b,rng,2) for b in bl]
            if not all(ts): why['tiling']+=1; break
            ms=[m for t in ts for m in t]; gs=groups(ms,rng)
            if gs: ok=(ms,gs); break
            why['groups']+=1
        if not ok: continue
        j=join(S,rng,3000,s); ms,gs=ok; seq=ring(ms,gs,j[1],(f[2][:5],0)) if False else ring(ms,gs,j[1],(sorted(S)[0],0))
        t=text(ms,gs,seq); print('%.1f (%s) %s singles %d bobs %d groups %s'%(v,score(S)[2],k,2*j[0],3*(len(j[1])-j[0]),''.join(sorted('abcdef'[g-1] for g in gs)))); open('%s/p%d.txt'%(out,done),'w').write('%s\n%.1f %s %d\n'%(t,v,k,2*j[0])); done+=1
        if done>=N or time.time()-t0>50: break
    print('tried',seen,'made',done,dict(why))
