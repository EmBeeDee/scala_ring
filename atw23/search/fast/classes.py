import sys; sys.path.insert(0,'.')
from ringbobs import *
def rl(c,m): return ''.join(m[b] for b in c)
def canon(blocks):
    cells=[(c,l) for cs,q in blocks for c,l in ([(c,l) for c in cs for l in range(7)] if not q else [(c,l) for p in q for l,c in enumerate(p)])]
    S={c for c,_ in cells}; best=None
    for x in S:
        m=dict(zip(x,'53246')); k=tuple(sorted((rl(c,m),l) for c,l in cells))
        if best is None or k<best: best=k
    return best
seen={}
for line in list(open('keep/four-first.txt'))+list(open('four-more.txt')):
    if not line.endswith('\n'): continue
    blocks,calls=load(line); k=canon(blocks); shape=line.split()[0]
    if k not in seen: seen[k]=[shape,0,line,round(score({c for c,_ in k})[0],1)]
    seen[k][1]+=1
print(len(seen),'different plans:'); 
for i,(k,v) in enumerate(sorted(seen.items(),key=lambda x:-x[1][3])): print(i,v[0],'found',v[1],'times, music of courses',v[3]); open('keep/class%d.txt'%i,'w').write(v[2])
