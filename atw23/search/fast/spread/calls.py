# calls.py: on each known set of 23 courses, how many sets of calls of each kind stay inside the set; then the most bob sets any 23 in-course courses can have
import itertools,random,time
from collections import Counter
H='13527486'; PL=['12345678']
comp=lambda r,p:''.join(r[int(x)-1] for x in p)
for _ in range(6): PL.append(comp(PL[-1],H))
def rel(call): # place notation of the call after undoing 12
    def perm(p):
        r=list('12345678'); i=0
        while i<8:
            if str(i+1) in p: i+=1
            else: r[i],r[i+1]=r[i+1],r[i]; i+=2
        return ''.join(r)
    return comp(perm('12'),perm(call))
def orbits(L,call):
    g=rel(call); out=set()
    for x in L:
        o=[x]; y=comp(x,g)
        while y!=x and y in L: o.append(y); y=comp(y,g)
        if y==x and len(o)>1: out.add(frozenset(o))
    return out
for n in (2,1):
    C=open('spread/p%d.txt'%n).readline() if False else next(l for l in open('spread/p%d.txt'%n) if l.startswith('courses')).split()[1:]
    L={comp(c,p) for c in C for p in PL}; print('set',n,len(C),'courses; call sets inside it:',{c:(len(orbits(L,c)),sorted({len(o) for o in orbits(L,c)})) for c in ('14','16','18','1234','1256','123456','1458','1678')})
even=[c for c in itertools.permutations('23456') if sum(a>b for a,b in itertools.combinations(c,2))%2==0]; E=['1'+''.join(c)+'78' for c in even]; idx={c:i for i,c in enumerate(E)}
A={comp(c,p):(i,k) for i,c in enumerate(E) for k,p in enumerate(PL)}; Q=[]
for o in orbits(set(A),'14'): Q.append(tuple(sorted({A[x][0] for x in o})))
print(len(E),'in-course courses,',len(Q),'bob sets in all, courses in each',Counter(map(len,Q)))
by=[[] for _ in E]
for j,q in enumerate(Q):
    for c in q: by[c].append(j)
rng=random.Random(1); best=Counter(); t=time.time(); import math
while time.time()-t<25:
    S=set(rng.sample(range(60),23)); cnt=[sum(c in S for c in q) for q in Q]; f=sum(x==3 for x in cnt); T=1.0
    for s in range(20000):
        a=rng.choice(tuple(S)) if s%50==0 else None
        o=a if a is not None else rng.choice(list(S)); n=rng.randrange(60)
        if n in S: continue
        for j in by[o]: cnt[j]-=1
        for j in by[n]: cnt[j]+=1
        g=sum(x==3 for x in cnt); T=0.6*(0.15/0.6)**(s/20000)
        if g>=f or rng.random()<math.exp((g-f)/T): S.remove(o); S.add(n); f=g
        else:
            for j in by[o]: cnt[j]+=1
            for j in by[n]: cnt[j]-=1
    best[f]+=1
print('bob sets reached by annealing 23 courses:',sorted(best.items()))
