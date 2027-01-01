# rankrot.py DIR GROUPS PER_START: music of every rotation, lead head group arrangement and start of the plan in DIR, best first, for the opening check
import sys; sys.path.insert(0,'.')
from plan18 import *
d,gf,per=sys.argv[1],sys.argv[2],int(sys.argv[3]); rots=[list(map(int,l.split())) for l in open(d+'/rots.txt')]; X={}
for g in range(1,7):
    if os.path.exists(d+'/t%d.out'%g):
        rows=[list(map(float,l.split())) for l in open(d+'/t%d.out'%g)]
        for i,r in enumerate(rows): X[i,g]=r
have={g for _,g in X}; G=[list(map(int,l.split()[1])) for l in open(gf)]; G=[g for g in G if set(g)<=have]; R=len(next(iter(X.values())))-1; out=[]
for q,t in enumerate(rots):
    for g in G:
        rows=[X[w,o] for w,o in zip(t,g)]
        if min(r[0] for r in rows)<50: continue
        for s in range(R): out.append((sum(r[s+1] for r in rows),s,q,g))
out.sort(key=lambda z:-z[0]); n=Counter(); show=0
with open(d+'/best.txt','w') as f:
    for v,s,q,g in out:
        n[s]+=1
        if n[s]<=per: f.write('%.1f %d %s\n'%(v,s,' '.join('%d:%d'%x for x in zip(rots[q],g))))
        if show<12: print('%.1f start %d rotation %d groups %s'%(v,s,q,''.join('abcdef'[o-1] for o in g))); show+=1
for k in range(1,7):
    z=[o for o in out if len(set(o[3]))==k]
    if z: print(k,'groups: best',['%.1f'%o[0] for o in z[:3]],'of',len(z))
