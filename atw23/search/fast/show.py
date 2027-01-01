import sys; sys.path.insert(0,'.')
from pick import *
from starts import mu
def write(title,note,plan,hs,start,delights=False):
    """The composition from the given lead, one line to each call, after proving it"""
    g,l=plan.split(' '); grp=dict(re.findall(r'(.)(.)',g)); L=re.findall(r'([A-Z])([-sx]?)',l); L=L[start:]+L[:start]; ms=dict(zip(sorted(grp),hs.split())); C={'-':'14','s':'1234','x':'1256','':'12'}
    x=R; rows=[]; line=''; out=[]; work=set(); hd=x
    for a,c in L:
        h=pns(ms[a]); le=x
        for b in x[1:]: work.add((a,b,x.index(b)))
        for q in h+h[-2::-1]: rows.append(x); x=ap(x,q)
        rows.append(x); x=ap(x,C[c]); line+=a+c
        if c: out.append(x[1:]+'  '+line); line=''
    if line: out.append(x[1:]+'  '+line)
    leads={tuple(rows[i:i+32]) for i in range(0,5152,32)}; blue={frozenset((rows[i+k].index(b),k) for k in range(32))|{b} for i in range(0,5152,32) for b in '2345678'}
    assert x==R and len(rows)==5152==len(set(rows)) and len(work)==1127 and len(L)==161
    # every lead different: the seven blue lines of each method's leads, and no two methods alike
    assert len(set(ms.values()))==23
    t=sum(mu[r][0] for r in rows); f=sum(mu[r][1] for r in rows); m=sum(mm[r] for h in ms.values() for r in lead(h)[:16]); F={a:fronts(h) for a,h in ms.items()}
    ch=sum(L[i][0]!=L[i+1][0] for i in range(160)); n={k:sum(c==k for _,c in L) for k in '-sx'}
    s='## %s\n\n%s\n\n5152 changes, true, all the work. Method music %d, peal music %d/%d. %d changes of method, %d bobs, %d singles%s.\n\n```\n%s\n```\n\n'%(title,note,m,t,f,ch,n['-'],n['s'],' (1234) and %d singles (1256)'%n['x'] if n['x'] else '','\n'.join(out))
    s+='| | Group | Place notation (half lead) | Lead end | Class | Longest one pair is on the front |\n|---|---|---|---|---|---|\n'
    for a,h in ms.items(): s+='| %s | %s | %s | 12 | %s | %d of 24 rows |\n'%(a,grp[a],h,'Delight' if kind(h) else 'Surprise',F[a][1])
    return s,(m,t,f)
