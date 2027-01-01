# see23.py PLANTXT OUT...: the best saved sets of a 23-method plan, each rung in full from the rotation with the most music
import sys; sys.path.insert(0,'.')
from detail import *
plan=open(sys.argv[1]).read().strip(); S={}
for f in sys.argv[2:]:
    for l in open(f): i,h=[x.strip() for x in l.split('|')]; S[h]=(i,f)
if not S: print('no true set yet'); sys.exit()
M=max(rots(plan,next(iter(S))),key=lambda z:z[0]+z[2])[5]; names=sorted({a for a,_ in M}); out=[]
for h,(i,f) in S.items():
    ms={a:pns(x) for a,x in zip(names,h.split())}; x,rows=ring(M,ms); assert x==R and len(set(rows))==5152
    work={(a,b,rows[32*k].index(b)) for k,(a,_) in enumerate(M) for b in '2345678'}; assert len(work)==1127
    c=cnt(rows); out.append((cl(rows),c['5678'],c['8765'],c['4'],sum(mu[r][0] for r in rows),sum(mu[r][1] for r in rows),int(i.split()[1]),i,f,h))
seq=[a for a,_ in M]; print(len(out),'true sets; changes of method',sum(a!=b for a,b in zip(seq,seq[1:])),'calls',Counter(e for _,e in M))
print('CompLib 5678 8765 runs4 total r56 method')
key=lambda o:-(o[0]/2+(o[3]+o[1]+o[2])*.6+o[6]*.1); out.sort(key=key); last=None; k=0
for o in out:
    if o[:7]!=last: print(o[:7],o[7][:60]); last=o[:7]; k+=1
    if k==6: break
open('see23-best.txt','w').write('0s 0 (0/0) |'+out[0][9]+'\n')
