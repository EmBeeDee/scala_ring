import sys,re; sys.path.insert(0,'.')
from build import *
b=open('/tmp/atw23/../src/main/scala/net/snowtiger/spliced/atw/anneal/AtwPlan.scala').read()
b=b[b.index('val MythicalBeasts'):]; p=''.join(re.findall(r'"([^"]*)"',b)[:3]); print(p[:400])
g,l=p.split(' ',1); l=l.replace(' ',''); G0={a:x for a,x in re.findall(r'([A-Z])([a-m])',g)}; grp={a:'abcdef'.index(x)+1 if x<'g' else 'ghijkl'.index(x)+1 for a,x in G0.items()}; L=re.findall(r'([A-Z])([-s]?)',l); print(len(grp),len(L))
x=R; where={}; courses=Counter(); 
for a,c in L:
    k=WHERE.get(x); where.setdefault(a,[]).append(k); courses[k and k[0]]+=1
    le=comp(x,PL[grp[a]]); pl='12' if G0[a]<'g' else '18'; x=ap(ap(le,pl),{'-':'14','s':'1234','':pl}[c])
print('comes round',x==R,'| leads with tenors parted',courses[None],'| courses',len([c for c in courses if c]),'| leads rung of each:',sorted(courses.values()))
sg=lambda c:'+' if sgn(c)==base else '-'
for a in sorted(where): print(a,G0[a],' '.join('%s%s%d'%(k[0],sg(k[0]),k[1]) if k else 'parted' for k in sorted(where[a],key=lambda k:k[1] if k else 9)))
full={c for c in courses if c and courses[c]==7}; print('whole courses',len(full),Counter(sg(c) for c in full),' part courses',{c+sg(c):n for c,n in courses.items() if c and n<7})
# groups of methods which share courses with each other and nobody else
ms=sorted(where); par={m:m for m in ms}
def f(x):
    while par[x]!=x: x=par[x]
    return x
own={}
for m in ms:
    for k in where[m]:
        c=k[0]; own.setdefault(c,set()).add(m)
for s in own.values():
    s=sorted(s)
    for m in s[1:]: par[f(m)]=f(s[0])
G=Counter(f(m) for m in ms); print('groups which share no course with other methods:',[(n,[m for m in ms if f(m)==r]) for r,n in G.items()])
for r in G:
    M=[m for m in ms if f(m)==r]; C=sorted({k[0] for m in M for k in where[m]}); print(len(M),'methods in',len(C),'courses:',' '.join(c+sg(c)+str(courses[c]) for c in C))
