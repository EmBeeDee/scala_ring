# versions.py PART PARTS SECONDS: every rotation and lead head arrangement of the second 23-method plan, with the music open to it and its best calling
import sys,os; sys.path.insert(0,'.')
from calling import *
part,parts,secs=int(sys.argv[1]),int(sys.argv[2]),float(sys.argv[3]); d='rot1'
T=[l.split() for l in open(d+'/t1.in')]; W=[tuple(WHERE[h][0] for h in t[2:]) for t in T]; rots=[list(map(int,l.split())) for l in open(d+'/rots.txt')]
X={(i,g):list(map(float,l.split())) for g in range(1,7) for i,l in enumerate(open(d+'/t%d.out'%g))}
G=[list(map(int,l.split()[1])) for l in open('gr1.txt')]; jobs=[(q,g) for q in range(7) for g in G if len(set(g))>=3]
for n,(q,g) in enumerate(jobs):
    if n%parts!=part: continue
    rows=[X[w,o] for w,o in zip(rots[q],g)]; R=len(rows[0])-1; few=min(r[0] for r in rows)
    v=sorted(((sum(r[s+1] for r in rows),s) for s in range(R)),reverse=True)[:2]
    b,k=bestcall([W[i] for i in rots[q]],g,secs); c=Counter(g)
    print('%d groups %s rot %d %s music %s fewest %d changes %s run %s callings %d'%(len(c),' '.join('%s%d'%('abcdef'[o-1],m) for o,m in c.most_common()),q,''.join('abcdef'[o-1] for o in g),' '.join('%.1f@%d'%x for x in v),few,b and b[0][0],b and -b[0][1],k),flush=True)
