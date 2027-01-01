# Writes the ways one method can be ATW, for closed.cpp
exec(open('joins.py').read().split("print('ways for")[0])
def rel(s,by):
    m=dict(zip('53246',by)); return tuple(''.join(m[b] for b in c) for c in s)
idx={c:i for i,c in enumerate(POS)}
with open('placements.txt','w') as f:
    for s in CS:
        if len(set(s))==1: continue
        for by in POS: f.write(' '.join(str(idx[c]) for c in rel(s,by))+'\n')
nines=set()
for l in open('nines.txt'):
    if l.startswith('NINE'): nines.add(frozenset(c for m in l.split()[1:] for c in m.split(',')))
one=next(iter(nines)); orbit=set()
for by in ALL:
    m=dict(zip('53246',by)); o=frozenset(''.join(m[b] for b in c) for c in one); orbit.add(o)
even={o for o in orbit if sgn(next(iter(o)))==base}
print('nine course sets',len(nines),'all one set relabelled',nines==even)
