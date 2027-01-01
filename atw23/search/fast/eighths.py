# Which methods of the bobs-only plan can be free of calls, so that they could have 8ths place lead ends?
import sys; sys.path.insert(0,'.')
from ringbobs import *
d=sys.argv[1]; T=[l.split() for l in open(d)]; ms=[tuple(WHERE[h][0] for h in t[2:]) for t in T]; gs=[int(t[1]) for t in T]
cells={(c,l):i for i,m in enumerate(ms) for l,c in enumerate(m)}; S={c for c,_ in cells}; arrive={(c,(l+gs[i])%7):i for (c,l),i in cells.items()}
v=[(l,q) for (l,f),q in BOB.items() if all((c,l) in cells for c in q)]; sols=[]
def go(i,par,use,ch,left):
    if left==1: sols.append(ch); return
    if i==len(v) or left-1>2*(len(v)-i): return
    l,q=v[i]; r=[par[c] for c in q]
    if len(set(r))==3 and not any((c,l) in use for c in q): go(i+1,{c:(r[0] if p in r else p) for c,p in par.items()},use|{(c,l) for c in q},ch+[(l,q)],left-2)
    go(i+1,par,use,ch,left)
go(0,{c:c for c in S},frozenset(),[],len(S)); print('bob sets available',len(v),'; different callings',len(sols))
free=Counter(); best=[]
for s in sols:
    called={arrive[c,l] for l,q in s for c in q}; f=tuple(chr(65+i) for i in range(23) if i not in called); free[f]+=1
print('methods never followed by a call, over all callings:'); [print('  ',n,'callings:',''.join(f) or 'none') for f,n in free.most_common(12)]
near=Counter()
for s in sols:
    k=Counter(arrive[c,l] for l,q in s for c in q); near[tuple(sorted(k.get(i,0) for i in range(23))[:4])]+=1
print('calls after the four least-called methods:',near.most_common(4))
