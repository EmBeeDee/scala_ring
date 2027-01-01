# mkp3.py DIR LIST COUNT PER_START: complete plans from a list of arrangements, each rung as a check
import sys; sys.path.insert(0,'.')
from ringbobs import *
d,lst,want,most=sys.argv[1],sys.argv[2],int(sys.argv[3]),int(sys.argv[4]); T=[l.split() for l in open(d+'/table.in')][::6]; W={i:tuple(WHERE[h][0] for h in t[2:]) for i,t in enumerate(T)}; calls=json.load(open(d+'/calls.json')); per=Counter(); k=0
for f in map(str.split,open(d+'/'+lst)):
    s=int(f[1]); pg=[tuple(map(int,x.split(':'))) for x in f[2:]]
    if per[s]>=most: continue
    per[s]+=1; ms=[W[p] for p,_ in pg]; gs=[g for _,g in pg]; at=[(c,0) for c in sorted({c for m in ms for c in m}) if any(m[0]==c for m in ms)]; seq=ringm(ms,gs,calls,at[0]); assert check(ms,gs,seq,at[0])[:4]==(True,161,1127,23)
    open('%s/p%d.txt'%(d,k),'w').write(text(ms,gs,seq)+'\n'); open('%s/p%d.start'%(d,k),'w').write(str(s))
    with open('%s/p%d.plan'%(d,k),'w') as o:
        for i,m in enumerate(ms): o.write('%s %d %s\n'%(chr(65+i),gs[i],' '.join(LH[c,l] for l,c in enumerate(m))))
    print('p%d'%k,f[0],'start',s,'groups',''.join(sorted('abcdef'[g-1] for g in gs)),'bobs',sum(x=='-' for _,x in seq),'singles',sum(x=='s' for _,x in seq),'changes',sum(a[0]!=b[0] for a,b in zip(seq,seq[1:]))); k+=1
    if k>=want: break
