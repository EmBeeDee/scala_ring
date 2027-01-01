# Rings each plan from its text with code that shares nothing with the search
import sys,re
R='12345678'
def ap(r,pl):
    r=list(r); i=1
    while i<=8:
        if str(i) in pl: i+=1
        else: r[i-1],r[i]=r[i],r[i-1]; i+=2
    return ''.join(r)
def comp(a,p): return ''.join(a[int(c)-1] for c in p)
H='13527486'; PL=[R]
for _ in range(6): PL.append(comp(PL[-1],H))
n=ok=0; seen=set()
for l in open(sys.argv[1]):
    m=re.match(r'^((?:[A-Z][a-m]){23}) ([A-Z\-s]+)$',l.strip())
    if not m: continue
    n+=1; g=dict(re.findall(r'(.)(.)',m.group(1))); x=R; heads=[]; atw=set()
    for a,c in re.findall(r'([A-Z])([-s]?)',m.group(2)):
        o='abcdef'.index(g[a])+1 if g[a]<'g' else {'g':1,'h':2,'j':3,'k':4,'l':5,'m':6}[g[a]]
        heads.append(x); atw|={(a,b,p) for p,b in enumerate(x) if p}
        le=ap(comp(x,PL[o]),'12' if g[a]<'g' else '18'); heads.append(le); x=ap(le,{'-':'14','s':'1234','':'12' if g[a]<'g' else '18'}[c])
    good=x==R and len(heads)==322==len(set(heads)) and len(atw)==1127; ok+=good; seen.add(l)
print('plans rung',n,'different',len(seen),'proved',ok)
