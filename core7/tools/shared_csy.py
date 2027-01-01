"""For each peal given, one per line with | at the part ends: for each choice of the part that differs, the fewest pieces of Cambridge, Superlative and Yorkshire work left out if their course had the same methods in two parts, whichever methods are chosen, and which pieces. Truth is not considered, so this is a lower bound."""
import sys,re,itertools
from prover import *
from score import *
G='CSY'
def bits(items):
    v=0
    for (m,b,p) in items: v|=1<<(G.index(m)*49+(b-2)*7+p-2)
    return v
def bound(t):
    ps=[bare(p) for p in t.split('|') if p.strip()]; ld=prove(''.join(ps),1)[4]; tk=[re.findall(r"[A-Z][-']?",p) for p in ps]
    first=[re.sub(r'[\[\]{} ]','',x) for x in [ps[0]]][0]; n=len(tk[0]); s=[i for i in range(n-6) if tk[0][i+6][1:]=="'" and all(x[0] in G for x in tk[0][i:i+7]) and all(len(x)==1 for x in tk[0][i:i+6])]
    if not s: return None
    s=s[0]; off=0; lead=[]; course=set()
    for p in tk: lead.append([ld[off+s+i][0] for i in range(7)]); course|={off+s+i for i in range(7)}; off+=len(p)
    work=lambda h,m:{(m,int(h[q-1]),q) for q in range(2,9)}
    have=set().union(*[work(x[0],x[1]) for i,x in enumerate(ld) if i not in course and x[1] in G])
    need=((1<<147)-1)&~bits(have); best=[]
    for odd in range(3):
        opt=[{bits(set().union(*[work(lead[p][i],w if p==odd else v) for p in range(3)]))&need for v in G for w in G} for i in range(7)]
        def half(r):
            a={0}
            for i in r: a={x|o for x in a for o in opt[i]}
            return list(a)
        A=half(range(4)); B=half(range(4,7)); n=need.bit_count()
        m=max((x|y for x in A for y in B),key=int.bit_count); lost=need&~m; best.append((n-m.bit_count(),odd+1,' '.join(f'{G[k//49]}:bell {k//7%7+2} place {k%7+2}' for k in range(147) if lost>>k&1)))
    return sorted(best)
seen={}
for f in sys.argv[1:]:
    for l in open(f):
        if l.count('|')==3: seen[l.strip()]=1
r=[(bound(t),t) for t in seen]; r=[x for x in r if x[0]]; r.sort(); print(len(r),'peals; least short',[x[0][0][:2] for x in r])
for x in r[:3]: print(*x[0],sep='\n'); print('   ',x[1])
