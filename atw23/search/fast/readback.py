# readback.py MDFILE SECTION...: ring compositions as written in a compositions file and count them again
import sys; sys.path.insert(0,'.'); sys.path.insert(0,'cls')
import builtins; o=builtins.open; md=sys.argv[1]
builtins.open=lambda p,*a,**k:o(md if str(p).endswith('compositions.md') else p,*a,**k)
import score
from detail import cnt,cl,mu
for n in map(int,sys.argv[2:]):
    C=score.call(n); ms=score.meths(n); R=score.rows(C,ms); a=[m for m,_ in C]; run=mx=1
    for x,y in zip(a,a[1:]): run=run+1 if x==y else 1; mx=max(mx,run)
    work={(m,b,R[32*k].index(b)) for k,m in enumerate(a) for b in '2345678'}
    print(n,'rows',len(R),'different',len(set(R)),'leads',len(set(zip(a,(R[32*k] for k in range(161))))),'work',len(work),'of',23*49,'CompLib about',cl(R),'music %d/%d'%(sum(mu[r][0] for r in R),sum(mu[r][1] for r in R)),dict(cnt(R)),'longest run',mx,'changes',sum(x!=y for x,y in zip(a,a[1:])))
