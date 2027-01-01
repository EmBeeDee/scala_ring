# compare.py NUMBER...: the written compositions side by side, rung from the rows
import sys; sys.path[:0]=['.','cls','nov']
from itertools import groupby
from collections import Counter
import score, variety as V
from places import sect,half
from pick import kind
from detail import pns,ring,R,cnt,cl,mu
A=V.load()
for n in map(int,sys.argv[1:]):
    C=score.call(n); Z=score.meths(n); ms={a:pns(h) for a,(h,_) in Z.items()}
    M=[(a,{'':Z[a][1],'-':'14','s':'1234'}[c]) for a,c in C]; x,rows=ring(M,ms); assert x==R and len(set(rows))==5152
    s=[''.join(map(str,r)) for r in rows]; c=cnt(rows); T=[h for _,h in A[n]]; S=[V.secs(h) for h in T]
    runs=[len(list(g)) for _,g in groupby(a for a,_ in M)]
    q=[sum(r[i:i+4] in('5678','8765') for r in s) for i in (0,4)]
    quarter=[sum(any(r[i:i+4] in('5678','8765') for i in(0,4)) for r in s[k*1288:(k+1)*1288]) for k in range(4)]
    print(n,'est',cl(rows),'5678/8765/6578/runs',c['5678'],c['8765'],c.get('6578'),c['4'],'front/back',q,'by quarter',quarter,'| com',len(runs)-1,'longest',max(runs),'runs of 2+',sum(r>1 for r in runs),'| sections',[len({z[j] for z in S}) for j in range(4)],'biggest',[Counter(z[j] for z in S).most_common(1)[0] for j in range(2)],'| delight',sum(kind(h)>0 for h in T),'| right place 4..0',[sum(4-sect(h).count('R')==k for h in T) for k in range(5)],'share %d%%'%round(sum(sect(h).count('R') for h in T)/.92))
