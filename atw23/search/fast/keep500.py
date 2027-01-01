# keep500.py OUT...: saved sets which keep composition 13's 5678s, 8765s and 4-bell runs and score more on CompLib's scale
import sys; sys.path.insert(0,'.')
from detail import *
plan=open('g0/p2.txt').read().strip(); known=open('keep/c13.out').read().split('|')[1].strip()
M=best(plan,known)[0][3]; names=sorted({a for a,_ in M}); mm0=lambda i:int(i.split()[1]); out=[]; seen=set()
for f in sys.argv[1:]:
    for l in open(f):
        i,h=[x.strip() for x in l.split('|')]
        if h in seen: continue
        seen.add(h); ms={a:pns(x) for a,x in zip(names,h.split())}; x,rows=ring(M,ms); assert x==R and len(set(rows))==5152
        c=cnt(rows); t=sum(mu[r][0] for r in rows); q=sum(mu[r][1] for r in rows); out.append((cl(rows),c['5678'],c['8765'],c['4'],c['6578'],t,q,i,f,h))
good=[o for o in out if o[1]>=28 and o[2]>=18 and o[3]>=177 and o[0]>498]
near=[o for o in out if o[1]+o[2]>=46 and o[3]>=175 and o[0]>498 and o not in good]
print(len(out),'sets',len(good),'pass',len(near),'near'); print('CompLib 5678 8765 runs4 6578 total r56')
for name,g in (('PASS',good),('NEAR',near),('ANY',out)):
    g.sort(key=lambda o:(-o[0]-o[3]-o[1]-o[2])); last=None; k=0
    for o in g:
        if o[:7]!=last: print(name,o[:9]); last=o[:7]; k+=1
        if k==(10 if name=='PASS' else 4): break
