import sys,itertools
sys.path.insert(0,'.')
import tile
from link12 import *
cos=[''.join(p) for p in itertools.permutations('23456') if tile.even([tile.START.index(c) for c in p])]
ix={c:i for i,c in enumerate(cos)}
# which bob triples of coursing orders exist: from any whole course, bob the lead whose lead end allows it and keeps 7,8 coursing
lhs={comp(ch_of(c),LH[p]):(c,p) for c in cos for p in range(7)}
trip=set()
for c in cos:
    for p in range(7):
        y=succ(comp(ch_of(c),LH[(p-1)%7]),1,B)
        if y in lhs:
            c2,p2=lhs[y]; y2=succ(comp(ch_of(c2),LH[(p2-1)%7]),1,B)
            if y2 not in lhs: continue
            c3,p3=lhs[y2]
            if not p==p2==p3: continue
            trip.add((tuple(sorted((ix[c],ix[c2],ix[c3]))),p,p2))
print('coursing orders',len(cos),'bob triples',len({t[0] for t in trip}),'positions',sorted({(t[1],t[2]) for t in trip}),file=sys.stderr)
pl=set()
for pt in tile.pats:
    for img in cos:
        m=dict(zip(tile.START,img)); s=tuple(ix[tile.relabel(c,m)] for c in pt)
        rows=[comp(ch_of(cos[c]),LH[p]) for p,c in enumerate(s)]
        assert all(len({r[i] for r in rows})==7 for i in range(1,8))
        pl.add(s)
with open('place60.txt','w') as f:
    f.write('%d %d\n'%(len(pl),len({t[0] for t in trip})))
    f.write(' '.join(cos)+'\n')
    for s in sorted(pl): f.write(' '.join(map(str,s))+'\n')
    for t in sorted({t[0] for t in trip}): f.write(' '.join(map(str,t))+'\n')
print('placements',len(pl),file=sys.stderr)
