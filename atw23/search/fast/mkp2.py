# mkp2.py DIR COUNT PER_START: complete plans from DIR/best.txt
import sys,json; sys.path.insert(0,'.')
from mkbs import *
d,want,most=sys.argv[1],int(sys.argv[2]),int(sys.argv[3]); T=[l.split() for l in open(d+'/table.in')][::6]; W={i:[WHERE[h][0] for h in t[2:]] for i,t in enumerate(T)}; calls=json.load(open(d+'/calls.json')); per=Counter(); seen=set(); k=0; S=sorted({c for m in W.values() for c in m})
for f in map(str.split,open(d+'/best.txt')):
    st=int(f[1]); pg=[tuple(map(int,x.split(':'))) for x in f[2:]]; key=(st,tuple(pg))
    if key in seen or per[st]>=most: continue
    seen.add(key); per[st]+=1; ms=[tuple(W[p]) for p,_ in pg]; gs=[g for _,g in pg]; seq=ringm(ms,gs,calls,(S[0],0)); assert len(seq)==161 and len({i for i,_ in seq})==23
    open('%s/p%d.txt'%(d,k),'w').write(text(ms,gs,seq)+'\n'); open('%s/p%d.start'%(d,k),'w').write(str(st))
    with open('%s/p%d.plan'%(d,k),'w') as o:
        for i,m in enumerate(ms): o.write('%s %d %s\n'%(chr(65+i),gs[i],' '.join(LH[c,l] for l,c in enumerate(m))))
    print('p%d'%k,f[0],'start',st,'groups',''.join(sorted('abcdef'[g-1] for g in gs)),'most leads in one course',Counter(max(Counter(m).values()) for m in ms[:9]),'changes',sum(a[0]!=b[0] for a,b in zip(seq,seq[1:]))); k+=1
    if k>=want: break
