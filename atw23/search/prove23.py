import re,html,sys
from collections import Counter,defaultdict
src=open(sys.argv[1],errors='replace').read()
M={n[0]:(n,p,g) for n,p,g in re.findall(r'writePn\("([^"]+)", "([^"]+)", "(\w)"\)',src)}
M['L']=('Lessness','-3-4-56-6-2-5-4-5','f')
assert len(M)==23
def tok(s):
    if s=='-': return s
    if int(s[0])%2==0: s='1'+s
    if int(s[-1])%2==1: s+='8'
    return s
def expand(p): return [tok(t) for t in re.findall(r'-|\d+',p)]
def apply(r,c):
    r=list(r); i=1
    pl=set() if c=='-' else set(map(int,c)); out=r[:]
    while i<=8:
        if i in pl: i+=1
        else:
            assert i<8 and i+1 not in pl,(c,i); out[i-1],out[i]=r[i],r[i-1]; i+=2
    return ''.join(out)
LH=dict(a='13527486',b='15738264',c='17856342',d='18674523',e='16482735',f='14263857')
half={}
for k,(n,p,g) in M.items():
    h=expand(p); assert len(h)==16,(n,len(h),h); half[k]=h
    r='12345678'; le='18' if g>'f' else '12'
    path=[]
    for c in h+h[:15][::-1]+[le]: r=apply(r,c); path.append(r.index('1')+1)
    assert path[:16]==[2,1,2,3,4,3,4,5,6,5,6,7,8,7,8,8] or path[:3]==[2,1,2],(n,path)
    ok=(LH.get(g)==r) if g in LH else r
    print(f'{n:12} {g} lead head {r} {"ok" if ok is True else ok}',end=';  ')
print()
txt="""WZ. ZYF.FROWZY.HGLITC.ROW.BUNKDE.YFRO. P.AMPSV.PSVAM.SVAM. V.VA.H GLIT.GLITCH.TCHGLI.C.UN. ITCHG.TCHGLI. CHG.OWZYF'DEBUNK' R.Y. BUNKD.KDEBUN.UNKDEB.E.MPSVA. FROWZ.LIT.L. ZYFRO.EBUNKD.FROWZY.W. KDEB. MPS.SVAMP.AMPS."""
page=re.sub(r'<[^>]+>','',src)
s=txt.replace(' ',''); assert all(x in html.unescape(page) for x in txt.split()),[x for x in txt.split() if x not in html.unescape(page)]
leads=re.findall(r"([A-Z])([.']?)",s); assert ''.join(a+b for a,b in leads)==s
r='12345678'; seen=Counter(); atw=defaultdict(set); heads=[]
for k,c in leads:
    h=half[k]; le={'':'18' if M[k][2]>'f' else '12','.':'14',"'":'1234'}[c]
    assert not(c and M[k][2]>'f'),'call at an 8ths place method'
    heads.append((k,r)); 
    for b in '2345678': atw[k].add((b,r.index(b)))
    for ch in h+h[:15][::-1]+[le]: seen[r]+=1; r=apply(r,ch)
rows=list(seen)
print('leads',len(leads),'changes',32*len(leads),'ends in rounds',r=='12345678','repeated rows',sum(v-1 for v in seen.values()))
print('ATW',sum(map(len,atw.values())),'of',23*49,'; leads of each method',set(Counter(k for k,_ in leads).values()),'; COM',sum(a[0]!=b[0] for a,b in zip(leads,leads[1:])),'; bobs',sum(c=='.' for _,c in leads),'singles',sum(c=="'" for _,c in leads))
eld=len({(tuple(half[k]),) for k in half}); print('distinct half leads',eld)
runs=['1234','2345','3456','4567','5678','8765','7654','6543','5432','4321']
print('5678 at back',sum(x.endswith('5678') for x in rows),'; 6578 at back',sum(x.endswith('6578') for x in rows),'; 4-bell runs front+back',sum((x[:4] in runs)+(x[4:] in runs) for x in rows),'; 8765 back',sum(x.endswith('8765') for x in rows))
print('groups',sorted(Counter(v[2] for v in M.values()).items()))
print('methods with no call', [M[k][0] for k in sorted(M) if not any(c for a,c in leads if a==k)])
# coursing orders: which course each lead belongs to
co={}
P='12345678'
def corder(r):
    # coursing order of a plain-course-type lead head, tenors 7 8 fixed: walk positions 2,4,6,8,7,5,3
    cyc=[r[i-1] for i in (2,4,6,8,7,5,3)]; i=cyc.index('8'); cyc=cyc[i:]+cyc[:i]; return ''.join(cyc)
C=defaultdict(list)
for k,h in heads: C[corder(h)].append(k)
print('coursing orders',len(C),'tenors together',all(x.startswith('87') for x in C)); 
for x,v in C.items(): print(x[2:],''.join(sorted(v)),end='  ')
print()
print('queens (13572468)', '13572468' in seen, '; 4-runs + 6578 + queens', sum((x[:4] in runs)+(x[4:] in runs)+(x[4:]=='6578')+(x=='13572468') for x in rows))
print('5678/8765 front or back', sum((x[:4] in('5678','8765'))+(x[4:] in('5678','8765')) for x in rows))
st=Counter(re.match(r'-\d+|\d+[-.]\d*',p)[0] if p[0]=='-' else re.match(r'\d+[-.]',p)[0] for n,p,g in M.values()); print('starts',st)
print('unchanged method at a call/lead end',[(a[0]) for a,b in zip(leads,leads[1:]) if a[0]==b[0]],'last',leads[-1][0],'first',leads[0][0])
