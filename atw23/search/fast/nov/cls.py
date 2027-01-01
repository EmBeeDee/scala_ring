import sys; sys.path.insert(0,'.')
exec(open('nov/classes2.py').read().split('seen={}')[0])
import os
K={}
for i in (0,1): K[canon(load(open('keep/class%d.txt'%i).read())[0])]=i
W={}
for c in range(len(ORD)):
    for l in range(7): W[LH[ORD[c],l]]=(ORD[c],l)
def plan(d):
    cells={W[w] for l in open(d) for w in l.split()[2:9] if w in W}; S={c for c,_ in cells}; best=None
    for x in S:
        m=dict(zip(x,'53246')); k=tuple(sorted((rl(c,m),l) for c,l in cells)); best=k if best is None or k<best else best
    return len(cells),K.get(best)
for d in ['q0/p7.plan']+['m%d/any.plan'%i for i in range(8)]+['m0/p0.plan']:
    if os.path.exists(d): print(d,plan(d))
def cells_of(i): return [(c,l) for cs,q in load(open('keep/class%d.txt'%i).read())[0] for c,l in ([(c,l) for c in cs for l in range(7)] if not q else [(c,l) for p in q for l,c in enumerate(p)])]
def can(cells):
    best=None
    for x in {c for c,_ in cells}:
        m=dict(zip(x,'53246')); k=tuple(sorted((rl(c,m),l) for c,l in cells)); best=k if best is None or k<best else best
    return best
def mirror(cells):
    out=[]
    for c,l in cells:
        r=LH[c,l]; e=r[:2]+r[3]+r[2]+r[5]+r[4]+r[7]+r[6]; e=e.translate(str.maketrans('78','87')); out.append(W.get(e))
    return out
a,b=cells_of(0),cells_of(1); ma=mirror(a); print('mirror leads recognised',sum(x is not None for x in ma),'of',len(ma)); 
if None not in ma: print('plan 1 is plan 0 rung backwards:',can(ma)==can(b))
