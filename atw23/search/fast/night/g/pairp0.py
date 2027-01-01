# pair.py SECTION LETTER OTHERS: replace LETTER with an unnamed method, alone or along with one other method, using every place notation except 78s away from the half lead
import sys,re,time; sys.path.insert(0,'.'); sys.path.insert(0,'cls'); sys.path.insert(0,'nov')
import score
from detail import cnt,cl,mu,pns,ap,ring,R
from pick import lead,fronts,kind,mm
from names import name
import pickle
from line import line,false_heads
from detail import rots
T0=time.time(); k=int(sys.argv[4]); D=pickle.load(open('nov/choose-p0.pkl','rb'))[k]; M=max(rots(open('h18/a4/p0.txt').read().strip(),D[-1]),key=lambda z:z[0]+z[2])[5]
names=sorted({a for a,_ in M}); H=dict(zip(names,D[-1].split())); LE={a:e for a,e in M if e in('12','18')}; libs=[]; print(D[0],'library:',libs); V=sys.argv[1]; H.update(x.split('=') for x in sys.argv[5:]); ms={a:pns(h) for a,h in H.items()}; x,rows=ring(M,ms); assert x==R and len(set(rows))==5152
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
LN={}
def sf(a,h):
    if (a,h) not in LN: LN[a,h]=(line(h,LE[a])[2],false_heads(h,LE[a]),sum(mm[r] for r in lead(h)[:16]))
    return LN[a,h]
def val(o):
    d=[q-p for p,q in zip([sum(z) for z in zip(sf(V,H[V]),sf(o[6],H[o[6]]))],[sum(z) for z in zip(sf(V,o[8]),sf(o[6],o[9]))])]
    return o[0]/2+(o[1]+o[2]+o[3])*.6+o[7]*.1-.3*d[0]-.1*d[1],d
best=sorted(((val(o),o) for o in best),key=lambda z:-z[0][0])
base0=cl(rows)/2+(c['5678']+c['8765']+c['4'])*.6; print('BASE %.1f'%base0,V,H[V],sf(V,H[V]))
for (v,d),o in best[:6]: print('PAIR %.1f'%(v-base0),o[:8],'stiff/false change',d[:2],V,sf(V,o[8])[2],o[8],o[6],sf(o[6],o[9])[2],o[9])
