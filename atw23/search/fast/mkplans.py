import sys; sys.path.insert(0,'.')
from build import *
rng=random.Random(3); T=[l.split() for l in open('table.in')][::6]; W={i:([WHERE[h] for h in t[2:]],t[0]) for i,t in enumerate(T)}
B=[l.split() for l in open('best.txt')]; S5=frozenset(c for m,_ in W.values() for c,_ in m); calls=join(S5,rng,3000,20)
print('courses',len(S5),'singles',2*calls[0]); k=0; seen=set()
want=int(sys.argv[1]); per=Counter()
for f in B:
    st=int(f[1]); pg=[tuple(map(int,x.split(':'))) for x in f[2:]]; key=(st,tuple(p for p,_ in pg))
    if key in seen or per[st]>=int(sys.argv[2]): continue
    seen.add(key); per[st]+=1
    ms=[tuple(c for c,_ in W[p][0]) for p,_ in pg]; gs=[g for _,g in pg]
    for p,_ in pg: assert [l for _,l in W[p][0]]==list(range(7))
    seq=ring(ms,gs,calls[1],(sorted(S5)[0],0)); assert seq and len(seq)==161 and len({i for i,_ in seq})==23
    t=text(ms,gs,seq); open('v/b%d.txt'%k,'w').write(t+'\n'); open('v/b%d.start'%k,'w').write(str(st))
    print('b%d'%k,f[0],'start',st,'groups',''.join(sorted('abcdef'[g-1] for g in gs)),'nine',tuple(sorted(len(set(m)) for m in ms[:9])),'changes',sum(a[0]!=b[0] for a,b in zip(seq,seq[1:]))); k+=1
    if k>=want: break
