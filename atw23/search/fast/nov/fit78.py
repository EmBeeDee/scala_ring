# fit.py SECTION LETTER [wide]: every method that can take one letter's place in a composition, the other 22 left alone, rung in full and counted
import sys,re,time; sys.path.insert(0,'.'); sys.path.insert(0,'cls')
import score
from detail import cnt,cl,mu,pns,ap,ring,R
from pick import lead,fronts,kind,mm
from names import name
T0=time.time(); n=int(sys.argv[1]); V=sys.argv[2]; wide='wide' in sys.argv
C=score.call(n); H={a:h for a,(h,_) in score.meths(n).items()}; LE={a:e for a,(_,e) in score.meths(n).items()}
M=[(a,{'':LE[a],'-':'14','s':'1234'}[c]) for a,c in C]; ms={a:pns(h) for a,h in H.items()}
x,rows=ring(M,ms); assert x==R and len(set(rows))==5152
at=[k for k,(a,_) in enumerate(M) if a==V]; used={r for k,(a,_) in enumerate(M) if a!=V for r in rows[32*k:32*k+32]}
S0=[rows[32*k] for k in at]+[rows[32*k+31] for k in at]
blue=lambda S:{tuple(r.index(b) for r in S) for b in '2345678'}
lines=set().union(*(blue(lead(H[a])) for a in H if a!=V))
def pls(p): return set() if p=='-' else set(p)
def ok(pos,a,last):
    if (a=='-' and last=='-') or pls(a)&pls(last): return False
    cross='-' in (a,last)
    if pos in(2,3): return cross or min(a)>max(last) or max(a)<min(last)
    if pos in(10,11,14,15): return cross
    return True
def okwide(pos,a,last): return not((a=='-' and last=='-') or pls(a)&pls(last))
s1,i1,s2,i2,s3,i3,s4='- 38 36 34 58 56','14 1458 16 18','- 12 56 58','16 18 36 38','- 12 14 34','18 1258 1458 38 58','- 12 14 16 34 36 56'
hl='18 38 58 78'
if wide: s1,i1,s2,i2,s3,i3,s4='- 38 36 34 58 56 78 3458 3478 5678 3678','14 1458 16 18 1478 1678','- 12 56 58 78 16 1256 1278 18','16 18 36 38 1238 3678 1678','- 12 14 34 18 1234 58 38 78','18 1258 1458 38 58 1238 3458','- 12 14 16 34 36 56 1234 1256 3456 1236 1456'; ok=okwide
L=[x.split() for x in (s1,s1,s1,i1,s2,s2,s2,i2,s3,s3,s3,i3,s4,s4,s4)]; HL=hl.split(); found=[]
def go(p,st,seen,ch):
    if p==15:
        for h in HL:
            if pls(h)&pls(ch[-1]): continue
            if ap(st[0],h)==st[7]: found.append(ch+[h])
        return
    last=ch[-1] if ch else LE[V]
    for a in L[p]:
        if not ok(p+1,a,last): continue
        nx=[]; s2=set()
        for r in st:
            q=ap(r,a)
            if q in used or q in seen or q in s2: break
            s2.add(q); nx.append(q)
        else: go(p+1,nx,seen|s2,ch+[a])
def text(c):
    s=''
    for a in c: s+=a if a=='-' or not s or s[-1]=='-' else '.'+a
    return s
go(0,S0,frozenset(S0),[]); out=[]
n78=len(found); found=[c for c in found if not any(p!='-' and '7' in p and '8' in p or p in('1256','1234','3456','12','34','56','14','16','36') and False for p in c[:15])]; print(n78-len(found),'left out for 78s away from the half lead')
for c in found:
    h=text(c); k=kind(h); same=len(blue(lead(h))&lines); f=fronts(h)[1]
    if k==3 or same: continue
    m2=dict(ms); m2[V]=pns(h); x,rs=ring(M,m2); assert x==R and len(set(rs))==5152
    c=cnt(rs); d=sum(a!=b for a,b in zip(pns(h),pns(H[V])))
    out.append((cl(rs),c['5678'],c['8765'],c['4'],sum(mu[r][0] for r in rs),sum(mu[r][1] for r in rs),sum(mm[r] for r in lead(h)[:16]),'D' if k else 'S',f,d,(name(h,LE[V]) or [('',)])[0][0],h))
print('%s in composition %d: %d leads, %d methods fit, %d with all leads different and not Alliance, %.0fs'%(V,n,len(at),len(found),len(out),time.time()-T0))
print('CompLib 5678 8765 runs4 total r56 | own method music, class, front, changes different from the original, library name')
o0=[o for o in out if o[11]==H[V]][0]; print('keep all of 5678, 8765 and 4-bell runs, not in the library:'); [print('  KEEPS',*o) for o in sorted(out,key=lambda o:-o[0]) if all(o[i]>=o0[i] for i in (1,2,3)) and not o[10]]
out.sort(key=lambda o:-(o[0]/2+(o[1]+o[2]+o[3])*.6+o[6]*.1))
for o in out[:25]: print(*o)
o=[o for o in out if o[11]==H[V]]; print('ORIGINAL',*o)
near=sorted(out,key=lambda o:(o[9],-o[0]))[:12]; print('-- closest to the original')
for o in near: print(*o)
