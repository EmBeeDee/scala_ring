# same23.py: the versions of both 23-method plans which really differ: the same set of leads after renaming the bells, forwards or backwards, counts once
import sys,json; sys.path.insert(0,'.')
from collections import defaultdict
H='13527486'
def comp(r,p): return ''.join(r[int(x)-1] for x in p)
PL=['12345678']
for _ in range(6): PL.append(comp(PL[-1],H))
def inv(r):
    o=['']*8
    for i,c in enumerate(r): o[int(c)-1]=str(i+1)
    return ''.join(o)
def rel(r,g): return ''.join(g[int(c)-1] for c in r)
def end12(r): r=list(r); r[2],r[3]=r[3],r[2]; r[4],r[5]=r[5],r[4]; r[6],r[7]=r[7],r[6]; return ''.join(r)
def le(h,o): return end12(comp(h,PL[(o-1)%6+1]))
def canon(ms,os):
    best=None
    for g0 in {h for m in ms for h in m}:
        g=inv(g0); k=tuple(sorted((o,tuple(sorted(rel(h,g) for h in m))) for m,o in zip(ms,os)))
        if best is None or k<best: best=k
    return best
if __name__=='__main__':
    seen=defaultdict(list)
    for d,gf in (('rot0','gr0.txt'),('rot1','gr1.txt')):
        ways={(i,g):l.split()[2:] for g in range(1,7) for i,l in enumerate(open('%s/t%d.in'%(d,g)))}
        rots=[list(map(int,l.split())) for l in open(d+'/rots.txt')]; X={(i,g):list(map(float,l.split())) for g in range(1,7) for i,l in enumerate(open(d+'/t%d.out'%g))}
        for q,t in enumerate(rots):
            for l in open(gf):
                g=list(map(int,l.split()[1])); f=[ways[w,o] for w,o in zip(t,g)]; b=[[le(h,o) for h in m] for m,o in zip(f,g)]
                assert len({h for m in f for h in m})==161
                rows=[X[w,o] for w,o in zip(t,g)]; mus,s=max((sum(r[s+1] for r in rows),s) for s in range(len(rows[0])-1))
                seen[min(canon(f,g),canon(b,g))].append((d,q,''.join(map(str,g)),round(mus,2),s))
    v=sorted(seen.values(),key=lambda z:-max(x[3] for x in z)); print(sum(map(len,v)),'versions,',len(v),'really different; sizes',sorted(map(len,v))[:3],sorted(map(len,v))[-3:])
    json.dump(v,open('v23/versions.json','w'))
    for z in v[:8]: print(z)
    print('music left in the last',[max(x[3] for x in z) for z in v[-5:]])
