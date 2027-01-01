# front23.py PLANTXT OUT...: unbeaten saved sets on CompLib score, 5678s, 8765s, 4-bell runs and method music
import sys; sys.path.insert(0,'.')
from detail import *
plan=open(sys.argv[1]).read().strip(); S={}
for f in sys.argv[2:]:
    for l in open(f): i,h=[x.strip() for x in l.split('|')]; S[h]=(i,f)
M=max(rots(plan,next(iter(S))),key=lambda z:z[0]+z[2])[5]; names=sorted({a for a,_ in M}); out=[]
for h,(i,f) in S.items():
    ms={a:pns(x) for a,x in zip(names,h.split())}; x,rows=ring(M,ms); assert x==R and len(set(rows))==5152
    c=cnt(rows); out.append(((cl(rows),c['5678'],c['8765'],c['4'],int(i.split()[1])),'%d/%d'%(sum(mu[r][0] for r in rows),sum(mu[r][1] for r in rows)),i,f))
P=[o for o in out if not any(p[0]!=o[0] and all(a>=b for a,b in zip(p[0],o[0])) for p in out)]
seen=set(); print(len(out),'sets',len(P),'unbeaten')
for o in sorted(P,key=lambda o:-(o[0][0]/2+(o[0][1]+o[0][2]+o[0][3])*.6+o[0][4]*.1))[:14]:
    if o[0] not in seen: print(*o); seen.add(o[0])
