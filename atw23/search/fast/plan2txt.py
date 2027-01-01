# plan2txt.py "AeBd... leads" -> one line for each method
import re,sys
exec(open('../chk/plan5.py').read().split("def sign(co)")[0].split("g,t=''.join")[0].replace("src=open","src=open") if False else '')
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
g,t=sys.argv[1].split(' '); grp=dict(re.findall(r'(.)(.)',g)); x=R; lh={}
for a,c in re.findall(r'([A-Z])([-s]?)',t):
    lh.setdefault(a,[]).append(x); o='abcdef'.index(grp[a])+1; x=ap(ap(comp(x,PL[o]),'12'),{'-':'14','s':'1234','':'12'}[c])
assert x==R
for a in sorted(lh): print(a,'abcdef'.index(grp[a])+1,' '.join(lh[a]))
