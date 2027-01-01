# mkbs.py: checks each joinable plan: sharing-out, lead head groups, and a real calling
import sys,json,os; sys.path.insert(0,'.')
from build import *
ORD=[l.split()[0] for l in open('cmusic.txt')]
LK=[]
for l in open('links-bs.txt'):
    f=l.split(); n=int(f[1]); LK.append((int(f[0]),tuple(ORD[int(x)] for x in f[2:2+n]),f[2+n]))
def join(S,rng,tries,goal):
    v=[k for k in LK if set(k[1])<=S]; best=None
    for t in range(tries):
        par={c:c for c in S}; use=set(); n=len(S); ns=0; ch=[]; w=(.25,.7,1.4)[t%3]
        for l,q,k in sorted(v,key=lambda k:k[2].count('s')/(len(k[1])-1)+w*rng.random()):
            r=[par[c] for c in q]
            if len(set(r))<len(r) or any((c,l) in use for c in q): continue
            use|={(c,l) for c in q}; par={c:(r[0] if p in r else p) for c,p in par.items()}; n-=len(q)-1; ns+=k.count('s'); ch.append((l,q,k))
            if n==1: break
        if n==1 and (best is None or ns<best[0]):
            best=(ns,ch)
            if ns<=goal: break
    return best
def ringm(ms,gs,calls,start):
    at={(c,l):i for i,m in enumerate(ms) for l,c in enumerate(m)}; into={}
    for l,q,k in calls:
        for i,c in enumerate(q): into[c,l]=(k[i],q[(i+1)%len(q)])
    x=start; out=[]
    while True:
        i=at[x]; l=(x[1]+gs[i])%7; k,c=into.get((x[0],l),('',x[0])); out.append((i,k)); x=(c,l)
        if x==start or len(out)>200: break
    return out
if __name__=='__main__':
    rng=random.Random(9); seen=set(); n=0
    for line in open('plans-bs.txt'):
        f=line.split(); bl=[frozenset(x.split(',')) for x in f[4:7]]; S=frozenset().union(*bl); P={m:[[p for p in placements(b) if max(Counter(p).values())<=m] for b in bl] for m in (2,4)}
        j=join(S,rng,3000,int(f[1])); print(f[0],f[1],f[2],f[3],'placements',[len(p) for p in P[2]],[len(p) for p in P[4]],'calling',j and (j[0],Counter(k for _,_,k in j[1]),'bobs',sum(k.count('-') for _,_,k in j[1])))
        most=2 if all(tiling(b,rng,2) for b in bl) else 4 if all(tiling(b,rng,4) for b in bl) else 0; print('  leads of a method in one course: at most',most)
        if not j or not most: continue
        gs=None
        for _ in range(30):
            ms=[m for b in bl for m in tiling(b,rng,most)]; gs=groups(ms,rng)
            if gs: break
        if not gs: print('  no lead head groups'); continue
        seq=ringm(ms,gs,j[1],(sorted(S)[0],0)); print('  one round block of',len(seq),'leads,',len({(i) for i,_ in seq}),'methods, groups',''.join(sorted('abcdef'[g-1] for g in gs)),'changes',sum(a[0]!=b[0] for a,b in zip(seq,seq[1:])))
        d='m%d'%n; n+=1; os.makedirs(d,exist_ok=True); json.dump(j[1],open(d+'/calls.json','w'))
        with open(d+'/any.plan','w') as o:
            for i,m in enumerate(ms): o.write('%s %d %s\n'%(chr(65+i),gs[i],' '.join(LH[c,l] for l,c in enumerate(m))))
        open(d+'/any.txt','w').write(text(ms,gs,seq)+'\n')
        with open(d+'/table.in','w') as o:
            for b in range(3):
                for p in P[most][b]:
                    for g in range(1,7): o.write('%d %d %s\n'%(b,g,' '.join(LH[c,l] for l,c in enumerate(p))))
