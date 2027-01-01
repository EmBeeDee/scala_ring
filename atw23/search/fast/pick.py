# pick.py PLANTXT OUT...: complete sets with method music, peal music, front work and number of Delight methods
import sys,re; sys.path.insert(0,'.'); sys.path.insert(0,'../chk')
from starts import ringall,pns,ap
from back import turn
R='12345678'; mm={}
for l in open('rowmusic.txt'):
    r,t,f,q,m=l.split(); mm[r]=int(m)
def lead(h):
    c=pns(h); x=R; rows=[x]
    for q in c+c[-2::-1]: x=ap(x,q); rows.append(x)
    return rows[:32]
def fronts(h):
    n={}
    for r in lead(h):
        if r.index('1')>1: k=frozenset(r[:2]); n[k]=n.get(k,0)+1
    return len(n),max(n.values())
def kind(h):
    c=pns(h); n=sum(c[i]=='18' or set(c[i])=={'1','8'} for i in (3,7,11)); return n
def describe(plan,hs,full=True):
    ms=hs.split(); best=[]
    for d,p in (('forwards',plan),('backwards',turn(plan))):
        for t,f,j,fx in ringall(p,hs)[:4]: best.append((t+f,t,f,d,j,fx,p))
    best.sort(key=lambda x:-x[0]); F=[fronts(h) for h in ms]
    return sum(mm[r] for h in ms for r in lead(h)[:16]),best,F,sum(kind(h)>0 for h in ms)
