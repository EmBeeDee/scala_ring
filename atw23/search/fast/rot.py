# rot.py PLANLINE TILES DIR: rings every rotation of a plan in every lead head group, and writes one table row for each different method and group
import sys; sys.path.insert(0,'.')
from ringbig import *
from plan18 import ring18
line=open(sys.argv[1]).readline(); ms0,calls=loadbig(line); d=sys.argv[3]; os.makedirs(d,exist_ok=True); T=[]
for l in open(sys.argv[2]):
    T.append([tuple(ORD[int(x)] for x in m.split(',')) for m in l.split('|')[0].split()])
base=T[0]; key=lambda t:sorted(t)
rots=[[tuple(m[(l+q)%7] for l in range(7)) for m in base] for q in range(7)]; print('all rotations of the first:',{tuple(key(t)) for t in T}=={tuple(key(t)) for t in rots})
start=(min({c for m in base for c in m}),0); ways=sorted({m for t in rots for m in t}); print(len(ways),'different ways for a method')
for q,t in enumerate(rots):
    res=[]
    for g in range(1,7):
        ms=[(0,j,m) for j,m in enumerate(t)]; r=ring18(ms,[g]*23,calls,start); res.append((r['round'],r['leads'],r['both'],r['work'],r['bobs'],r['changes']))
    print('rotation',q,'by lead head group (round, leads, lead heads and ends, work, bobs, changes of method):',Counter(res) if len(set(res))<3 else res)
hs=lambda m:' '.join(LH[c,l] for l,c in enumerate(m))
open(d+'/any.plan','w').write(''.join('%s 1 %s\n'%(chr(65+i),hs(m)) for i,m in enumerate(rots[0])))
open(d+'/rots.txt','w').write('\n'.join(' '.join(str(ways.index(m)) for m in t) for t in rots)+'\n')
for g in range(1,7): open(d+'/t%d.in'%g,'w').write(''.join('%d %d %s\n'%(i,g,hs(m)) for i,m in enumerate(ways)))
