import sys; sys.path.insert(0,'.')
from ringbobs import *
def make(line,d,rng=random.Random(3)):
    blocks,calls=load(line); os.makedirs(d,exist_ok=True); rows=[]; ms=[]
    for b,(cs,q) in enumerate(blocks):
        P=q if q else [p for p in placements(frozenset(cs)) if max(Counter(p).values())<=2]; ms+= q if q else tiling(frozenset(cs),rng,2)
        rows+=[(b,p) for p in P]
    gs=groupsN(ms,rng); calls=[(l,BOB[l,frozenset(q)],k) for l,q,k in calls]; json.dump(calls,open(d+'/calls.json','w'))
    with open(d+'/any.plan','w') as o:
        for i,m in enumerate(ms): o.write('%s %d %s\n'%(chr(65+i),gs[i],' '.join(LH[c,l] for l,c in enumerate(m))))
    with open(d+'/table.in','w') as o:
        for b,p in rows:
            for g in range(1,7): o.write('%d %d %s\n'%(b,g,' '.join(LH[c,l] for l,c in enumerate(p))))
    print(d,'positions by group',dict(Counter(b for b,_ in rows)))
