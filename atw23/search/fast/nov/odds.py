# odds.py N: how many ways of ringing a method all the work fit inside random linked sets of 23 courses, against the two sets that work
import random,sys
from collections import Counter
P=[tuple(map(int,l.split())) for l in open('../chk/placements.txt')]; print(len(P),'ways in all, course numbers up to',max(map(max,P)),'; 1 in %.0f million'%(60**7/len(P)/1e6)); P=[p for p in P if max(Counter(p).values())<=3]; seen=set(); base=[]
for p in P:
    if p in seen: continue
    for i in range(7): seen.add(p[i:]+p[:i])
    base.append((sum(1<<c for c in set(p)),set(p)))
bobs=[]
for l in open('links-bs.txt'):
    v=list(map(int,l.split()[:2])); v+=map(int,l.split()[2:2+v[1]]) if v[1]==3 else []
    if v[1]==3 and max(v[2:5])<60: bobs.append(sum(1<<c for c in v[2:5]))
CO=[];Mf=[];Mb=[]
for l in open('cmusic.txt'): a,b,c=l.split(); CO.append(a); Mf.append(float(b)); Mb.append(float(c))
ix={c:i for i,c in enumerate(CO)}
def rel(c,x): q=dict(zip(CO[x],'53246')); return ix[''.join(q[z] for z in CO[c])]
REL=[[rel(c,x) for x in range(60)] for c in range(60)]
def music(S): return max(max(sum(M[REL[c][a]] for c in S) for a in S) for M in (Mf,Mb))
def ways(m):
    n=Counter(); w=0
    for b,s in base:
        if not b&~m:
            w+=7
            for c in s: n[c]+=1
    return w,n
def grow(rng):
    while True:
        m=rng.choice(bobs)
        for _ in range(300):
            b=rng.choice(bobs)
            if b&m and bin(b|m).count('1')<=23: m|=b
            if bin(m).count('1')==23: return m
rng=random.Random(1); W=[]; U=0; Q=[]
for _ in range(int(sys.argv[1])):
    m=grow(rng); w,n=ways(m); S=[c for c in range(60) if m>>c&1]; W.append(w); U+=any(n[c]==0 for c in S); Q.append(music(S))
W.sort(); Q.sort(); N=len(W); print(N,'random linked sets: ways middle',W[N//2],'top 1%',W[-N//100],'most',W[-1],'| sets with a course no method could use: %.1f%%'%(100*U/N),'| rough music middle %.1f top 1%% %.1f best %.1f'%(Q[N//2],Q[-N//100],Q[-1]))
for l in open(sys.argv[2]):
    m=int(l.split()[1]); S=[c for c in range(60) if m>>c&1]; print('plan',ways(m)[0],'music %.1f'%music(S))
