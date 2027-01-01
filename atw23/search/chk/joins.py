import sys,random
from itertools import permutations,combinations
from collections import Counter,defaultdict
def sgn(c): return sum(c[i]>c[j] for i in range(5) for j in range(i+1,5))%2
base=sgn('53246'); ALL=[''.join(p) for p in permutations('23456')]; POS=[c for c in ALL if sgn(c)==base]; NEG=[c for c in ALL if sgn(c)!=base]
# A course is the cycle 8 7 a b c d e; at lead l the bell in cyclic position i is in the place which held position i+l at lead 0
def at(co,l): cyc='78'+co; return tuple(cyc.index(b)+0 for b in '23456')
# all the work: each bell is at a different cyclic offset at every lead
def sets():
    out=[]; pos={c:[('78'+c).index(b) for b in '23456'] for c in POS}
    def go(l,ch,used):
        if l==7: out.append(tuple(ch)); return
        for c in POS:
            k=[(i,(p+l)%7) for i,p in enumerate(pos[c])]
            if all(x not in used for x in k): go(l+1,ch+[c],used|set(k))
    c='53246'; go(1,[c],{(i,p%7) for i,p in enumerate(pos[c])}); return out
CS=sets(); print('ways for one method to be ATW from a given first course',len(CS),'by distinct courses',sorted(Counter(len(set(s)) for s in CS).items()))
def rel(s,by):  # relabel bells so that the first course becomes by
    m=dict(zip('53246',by)); return tuple(''.join(m[b] for b in c) for c in s)
sev={+1:{frozenset(rel(s,by)) for s in CS if len(set(s))==7 for by in POS},-1:{frozenset(rel(s,by)) for s in CS if len(set(s))==7 for by in NEG}}
print('seven blocks of each sign',len(sev[1]),len(sev[-1]))
# bobs at the three tenors-together positions rotate three bells of the coursing order; read them off the plan's Q sets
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
def cl(row):
    for l,p in enumerate(PL):
        inv=p.index; ch=''.join(row[p.index(str(i))] for i in range(1,9))
        if ch[6:]=='78': return ''.join(ch[p2-1] for p2 in (5,3,2,4,6)),l
def called(co,l,pn):
    x=cl(ap(ap(comp(head(co),PL[l]),'12'),pn)); return x[0] if x and x[1]==l else None
bobs=set(); singles=set()
for c in ALL:
    for l in range(7):
        b=called(c,l,'14')
        if b: bobs.add((l,frozenset((c,b,called(b,l,'14')))))
        s=called(c,l,'1234')
        if s and s!=c: singles.add((l,frozenset((c,s))))
print('bob Q sets',len(bobs),'single Q sets',len(singles),'at leads',Counter(l for l,_ in bobs),Counter(l for l,_ in singles))
BS=[q for _,q in bobs]
def comps(cs):
    par={c:c for c in cs}
    def f(x):
        while par[x]!=x: x=par[x]
        return x
    n=0
    for q in BS:
        if q<=cs:
            n+=1; a=[f(c) for c in q]
            for y in a[1:]: par[f(y)]=f(a[0])
    return len({f(c) for c in cs}),n
print('one seven block: (separate parts when joined by bobs, bob Q sets)',Counter(comps(s) for s in sev[1]))
nines=[]
for l in open('nines.txt'):
    if l.startswith('NINE'):
        ms=[m.split(',') for m in l.split()[1:]]; nines.append(ms)
N={frozenset(c for m in ms for c in m) for ms in nines}; print('nine blocks',len(nines),'different course sets',len(N))
print('  distinct courses for each method',Counter(tuple(sorted(len(set(m)) for m in ms)) for ms in nines).most_common(5))
print('  one nine block (parts, bob Q sets)',Counter(comps(s) for s in N).most_common(8))
negmin=min(comps(s)[0] for s in sev[-1]); pairN=Counter()
SN=list(sev[-1]); prs=[(a,b) for a,b in combinations(SN,2) if not a&b]; print('disjoint pairs of sevens',len(prs))
P=list(sev[1]); pp=[(a,b) for a,b in combinations(P,2) if not a&b]
pc={frozenset(a|b):comps(a|b)[0] for a,b in pp}; print('  two sevens, parts',sorted(Counter(pc.values()).items()))
A=Counter(); B=Counter(); C=Counter(); random.seed(1); bestpair=min(pc.values())
Ns=list(N); random.shuffle(Ns)
import time; t=time.time(); used=0
for n in Ns:
    if time.time()-t>45: break
    used+=1
    for s in P:
        if not s&n: B[comps(s|n)[0]]+=1
    for u in pc:
        if not u&n: A[comps(u|n)[0]]+=1
    C[comps(n)[0]]+=1
print('nine blocks examined',used)
print('all 23 the same sign: parts left after bobs',sorted(A.items()))
print('nine and seven the same sign: parts',sorted(B.items()),'; the other seven adds',negmin)
print('nine alone parts',sorted(C.items()),'; two sevens of the other sign adds at least',bestpair)
