# show18.py PLANTXT OUT...: proves the best sets of a plan which has 8ths place methods, from their place notation alone, and writes the best one
import sys; sys.path.insert(0,'.')
from collections import Counter
from pick import *
from starts import mu
from names import name
from flag import lines,sc
def comp(a,p): return ''.join(a[int(c)-1] for c in p)
PL=[R]
for _ in range(6): PL.append(comp(PL[-1],'13527486'))
def leads(plan):
    """Every lead with the change made at its end"""
    g,l=plan.split(' '); grp=dict(re.findall(r'(.)(.)',g)); return [(a,{'-':'14','s':'1234','':'18' if grp[a]>'f' else '12'}[c]) for a,c in re.findall(r'([A-Z])([-s]?)',l)]
def back(L): return [(L[-1-i][0],L[(-2-i)%len(L)][1]) for i in range(len(L))]
def ends(L):
    own={}
    for a,e in L:
        if e in('12','18'): own.setdefault(a,set()).add(e)
    assert all(len(v)==1 for v in own.values()); return {a:min(v) for a,v in own.items()}
def ring(L,ms):
    x=R; rows=[]
    for a,e in L:
        for q in ms[a]+ms[a][-2::-1]: rows.append(x); x=ap(x,q)
        rows.append(x); x=ap(x,e)
    return x,rows
def best(plan,hs):
    names=sorted(re.findall(r'(.).',plan.split(' ')[0])); ms={a:pns(h) for a,h in zip(names,hs.split())}; out=[]
    for d,L in (('forwards',leads(plan)),('backwards',back(leads(plan)))):
        for j in range(161):
            M=L[j:]+L[:j]
            x=R; hd=[]; moved=set()
            for a,e in M:
                hd.append(x)
                for q in ms[a]+ms[a][-2::-1]: x=ap(x,q)
                if e=='14': moved|=set(x[1:4])
                if e=='1234': moved|=set(x[2:4])
                x=ap(x,e)
            if moved&set('78'): continue
            out.append((d,j,M))
    res=[]
    for d,j,M in out:
        x,rows=ring(M,ms); assert x==R and len(set(rows))==5152; res.append((sum(mu[r][0] for r in rows)+sum(mu[r][1] for r in rows),d,j,M))
    return max(res,key=lambda z:z[0]),len(res)
def write(title,note,M,hs):
    names=sorted({a for a,_ in M}); H=dict(zip(names,hs.split())); ms={a:pns(h) for a,h in H.items()}; own=ends(M); x,rows=ring(M,ms); S=[rows[i:i+32] for i in range(0,5152,32)]
    work={(a,b,s[0].index(b)) for (a,_),s in zip(M,S) for b in '2345678'}; blue={(a,tuple(r.index(b) for r in s)) for (a,_),s in zip(M,S) for b in '2345678'}
    assert x==R and len(rows)==5152==len(set(rows)) and len(work)==1127 and len(M)==161 and len(names)==23 and len({t for _,t in blue})==161
    assert all(e==own[a] or (e in('14','1234') and own[a]=='12') for a,e in M)
    grp={}
    for a in names:
        r=lead(H[a])[31]; grp[a]=('ghjklm' if own[a]=='18' else 'abcdef')[PL.index(ap(r,own[a]))-1]
    t=sum(mu[r][0] for r in rows); f=sum(mu[r][1] for r in rows); m=sum(mm[r] for h in H.values() for r in lead(h)[:16]); n=Counter(e for _,e in M); out=[]; line=''; x=R
    for i,(a,e) in enumerate(M):
        line+=a+{'14':'-','1234':'s'}.get(e,'')
        if e in('14','1234') or i==160: out.append((rows[32*i+32] if i<160 else R)[1:]+'  '+line); line=''
    ch=sum(M[i][0]!=M[i+1][0] for i in range(160)); F={a:fronts(H[a]) for a in names}; nm={a:name(H[a],own[a]) for a in names}
    s='## %s\n\n%s\n\n5152 changes, true, all the work. Method music %d, peal music %d/%d. %d changes of method, %d bobs, %d singles.\n\n```\n%s\n```\n\n| | Group | Place notation (half lead) | Lead end | Class | Library name | Longest one pair is on the front |\n|---|---|---|---|---|---|---|\n'%(title,note,m,t,f,ch,n['14'],n['1234'],'\n'.join(out))
    for a in names: s+='| %s | %s | %s | %s | %s | %s | %d of 24 rows |\n'%(a,grp[a],H[a],own[a],'Delight' if kind(H[a]) else 'Surprise',nm[a][0][0] if nm[a] else '',F[a][1])
    return s,dict(method=m,total=t,r56=f,changes=ch,bobs=n['14'],singles=n['1234'],delight=sum(kind(h)>0 for h in H.values()),eighths=[a for a in names if own[a]=='18'],groups=''.join(sorted(grp.values())),front=max(v[1] for v in F.values()),named=[(a,v[0][0]) for a,v in nm.items() if v],opens8=[(M[i][0],M[i+1][0]) for i in range(160) if M[i][1]=='18' and '8' in ms[M[i+1][0]][0]][:2])
if __name__=='__main__':
    plan=open(sys.argv[1]).read().strip(); L=sorted({l for f in sys.argv[2:] for l in lines(f)},key=lambda l:-sc(l)); print(L[0].split('|')[0]); hs=L[0].split('|')[1].strip(); b,n=best(plan,hs); s,v=write('x','x',b[3],hs); print('starts with 7 and 8 fixed',n,'| best',b[0],b[1],v); open('last18.md','w').write(s); print(s[:900])
