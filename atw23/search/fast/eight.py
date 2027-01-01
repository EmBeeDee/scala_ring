import sys; sys.path.insert(0,'.')
from ringbobs import *
T=[l.split() for l in open('q0/table.in')][::6]; W=[tuple(WHERE[h][0] for h in t[2:]) for t in T]; calls=json.load(open('q0/calls.json')); called={(c,l) for l,q,_ in calls for c in q}
free=lambda p,g: not any((c,(l+g)%7) in called for l,c in enumerate(W[p]))
F={(p,g) for p in range(len(W)) for g in range(1,7) if free(p,g)}; print('positions',len(W),'called places',len(called),'position and group pairs never followed by a call',len(F),'by block',Counter(T[p][0] for p,_ in F),'by group',Counter('abcdef'[g-1] for _,g in F))
with open('e0/table.in','w') as f:
    for t,w in zip(T,W):
        for g in range(1,13): f.write('%s %d %s\n'%(t[0],g,' '.join(t[2:])))
n=Counter(); out=[]
for l in open('q0/best400.txt'):
    x=l.split(); pg=[tuple(map(int,y.split(':'))) for y in x[2:]]; fr=[i for i,y in enumerate(pg) if y in F]; n[len(fr)]+=1
    for i in range(len(fr)):
        for j in range(i): out.append((float(x[0]),x[1],' '.join('%d:%d'%(p,g+6*(k in (fr[i],fr[j]))) for k,(p,g) in enumerate(pg))))
print('arrangements by number of call-free methods',dict(sorted(n.items()))); out.sort(key=lambda z:-z[0])
with open('e0/best.txt','w') as f:
    for v,s,r in out: f.write('%.1f %s %s\n'%(v,s,r))
print(len(out),'arrangements with two 8ths place methods, best',[(z[0],z[1]) for z in out[:4]])
