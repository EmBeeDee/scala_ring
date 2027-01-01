# pair.py SECTION LETTER OTHERS: replace LETTER with an unnamed method, alone or along with one other method, using every place notation except 78s away from the half lead
import sys,re,time; sys.path.insert(0,'.'); sys.path.insert(0,'cls')
import score
from detail import cnt,cl,mu,pns,ap,ring,R
from pick import lead,fronts,kind,mm
from names import name
import pickle
from detail import rots
T0=time.time(); k=int(sys.argv[4]); D=sorted(pickle.load(open('nov/choose-p2.pkl','rb')),key=lambda o:-o[0][4])[k]; M=max(rots(open('c3/p2.txt').read().strip(),D[-1]),key=lambda z:z[0]+z[2])[5]
names=sorted({a for a,_ in M}); H=dict(zip(names,D[-1].split())); LE={a:'12' for a in names}; libs=[(a,name(h,'12')[0][0]) for a,h in H.items() if name(h,'12')]; print(D[0],'library:',libs); V=libs[int(sys.argv[1])][0]; sys.argv[3]=libs[1-int(sys.argv[1])][0]; ms={a:pns(h) for a,h in H.items()}; x,rows=ring(M,ms); assert x==R and len(set(rows))==5152
own={a:[r for k,(b,_) in enumerate(M) if b==a for r in rows[32*k:32*k+32]] for a in H}; blue=lambda S:frozenset(tuple(r.index(b) for r in S) for b in '2345678'); BL={a:blue(lead(H[a])) for a in H}
def allpn():
    out=[]
    def go(i,p):
        if i>8: out.append(p or '-'); return
        go(i+1,p+str(i))
        if i<8: go(i+2,p)
    go(1,''); return [p for p in out if p!='12345678']
PN=allpn(); path=[1,2,1,2,3,4,3,4,5,6,5,6,7,8,7,8,8]
def moves(p,a,b):
    if a==b: return str(a) in p
    lo=min(a,b); s=set(p) if p!='-' else set(); return str(lo) not in s and str(lo+1) not in s and sum(int(c)<lo for c in s)%2==(lo-1)%2
L=[[p for p in PN if moves(p,path[i],path[i+1]) and not('7' in p and '8' in p)] for i in range(15)]; HL=[p for p in PN if '8' in p and moves(p,8,8) and len(p)<=4]
def cands(v,used):
    at=[k for k,(a,_) in enumerate(M) if a==v]; S0=[rows[32*k] for k in at]+[rows[32*k+31] for k in at]; f=[]
    def go(p,st,seen,ch):
        if p==15:
            f.extend(ch+[h] for h in HL if not(set(h)&set(ch[-1])) and ap(st[0],h)==st[7]); return
        last=ch[-1] if ch else LE[v]
        for a in L[p]:
            if a=='-'==last or (a!='-' and last!='-' and set(a)&set(last)): continue
            nx=[]; s2=set()
            for r in st:
                q=ap(r,a)
                if q in used or q in seen or q in s2: break
                s2.add(q); nx.append(q)
            else: go(p+1,nx,seen|s2,ch+[a])
    go(0,S0,frozenset(S0),[]); out=[]
    for c in f:
        s=''
        for a in c: s+=a if a=='-' or not s or s[-1]=='-' else '.'+a
        if kind(s)<3 and fronts(s)[1]<=12: out.append(s)
    return out
def rowsof(v,h):
    q=pns(h); q=q+q[-2::-1]; o=[]
    for k,(a,_) in enumerate(M):
        if a==v:
            y=rows[32*k]; o.append(y)
            for p in q: y=ap(y,p); o.append(y)
    return o[:] if len(o)==224 else 1/0
base=set().union(*(own[a] for a in H if a!=V)); one=cands(V,base); print('alone:',[(h,(name(h,LE[V]) or [('unnamed',)])[0][0]) for h in one])
best=[]
for X in sys.argv[3]:
    if X==V: continue
    used=set().union(*(own[a] for a in H if a not in(V,X))); lines=set().union(*(BL[a] for a in H if a not in(V,X))); A=[h for h in cands(V,used) if not name(h,LE[V]) and not blue(lead(h))&lines]; B=[h for h in cands(X,used) if h!=H[X] and not name(h,LE[X]) and not blue(lead(h))&lines]; tot=0
    RB=[(h,set(rowsof(X,h)),blue(lead(h))) for h in B+[H[X]]]
    for a in A:
        ra=set(rowsof(V,a)); ba=blue(lead(a))
        for b,rb,bb in RB:
            if ra&rb or ba&bb: continue
            tot+=1; m2=dict(ms); m2[V]=pns(a); m2[X]=pns(b); y,rs=ring(M,m2); assert y==R and len(set(rs))==5152; c=cnt(rs)
            best.append((cl(rs),c['5678'],c['8765'],c['4'],sum(mu[r][0] for r in rs),sum(mu[r][1] for r in rs),X,sum(mm[r] for h in (a,b) for r in lead(h)[:16])-sum(mm[r] for h in (H[V],H[X]) for r in lead(h)[:16]),a,b,fronts(a)[1],fronts(b)[1]))
    print(X,len(A),'for',V,len(B),'for',X,'pairs',tot,'%.0fs'%(time.time()-T0),flush=True)
c=cnt(rows); print('NOW',cl(rows),c['5678'],c['8765'],c['4'],sum(mu[r][0] for r in rows),sum(mu[r][1] for r in rows))
best.sort(key=lambda o:-(o[0]/2+(o[1]+o[2]+o[3])*.6+o[7]*.1))
for o in best[:8]: print('PAIR',*o)
