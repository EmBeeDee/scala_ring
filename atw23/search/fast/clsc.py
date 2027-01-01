# clsc.py: estimates CompLib's default music score for every saved set, and tries every rotation for the best of them
import sys,re; sys.path.insert(0,'.')
from show18 import *
W={}
def w(r):
    s=0
    for k in (4,5,6,7):
        for q in (r[:k],r[-k:]):
            d={int(b)-int(a) for a,b in zip(q,q[1:])}
            if d=={1} or d=={-1}: s+=1
    for q in (r[:4],r[-4:]):
        if q[2:]=='78' and set(q[:2])<=set('456'): s+=1
        if q in('5678','6578'): s+=1
        if q in('5678','6578','8765','7568','7658'): s+=1
    return s
from itertools import permutations
W={''.join(p):w(''.join(p)) for p in permutations('12345678')}
cl=lambda rows:sum(W[r] for r in rows)+63
def rots(plan,hs):
    names=sorted(re.findall(r'(.).',plan.split(' ')[0])); ms={a:pns(h) for a,h in zip(names,hs.split())}; res=[]
    for d,L in (('forwards',leads(plan)),('backwards',back(leads(plan)))):
        for j in range(161):
            M=L[j:]+L[:j]; x=R; moved=set(); rows=[]
            for a,e in M:
                for q in ms[a]+ms[a][-2::-1]: rows.append(x); x=ap(x,q)
                rows.append(x)
                if e=='14': moved|=set(x[1:4])
                if e=='1234': moved|=set(x[2:4])
                if moved&set('78'): break
                x=ap(x,e)
            else:
                assert x==R and len(set(rows))==5152
                res.append((cl(rows),sum(mu[r][0] for r in rows),sum(mu[r][1] for r in rows),d,j,M))
    return res
def one(M,hs):
    names=sorted({a for a,_ in M}); ms={a:pns(h) for a,h in zip(names,hs.split())}; x,rows=ring(M,ms); assert x==R and len(set(rows))==5152
    return cl(rows),sum(mu[r][0] for r in rows),sum(mu[r][1] for r in rows)
if __name__=='__main__':
    import time; t0=time.time()
    for name,pf,fs in [('mb2x18 p2','g0/p2.txt','keep/c12.out keep/c13.out keep/G2.out long/H142.out long/H42.out'),('mb2x18 p0','g0/p0.txt','keep/G0.out long/H41.out'),('one23 c2p2','c2/p2.txt','c2/p2.out c2/T62.out c2/T162.out')]:
        plan=open(pf).read().strip(); seen={}
        for f in fs.split():
            for l in open(f):
                h=l.split('|')[1].strip(); seen.setdefault(h,(l.split('|')[0].strip(),f))
        M=best(plan,next(iter(seen)))[0][3]; out=[]
        for h,(i,f) in seen.items():
            try: out.append((one(M,h),i,f,h))
            except AssertionError: print('bad',i,f)
        out.sort(key=lambda x:-x[0][0]); print('==',name,len(out),'sets %.0fs'%(time.time()-t0))
        for f in ('keep/c12.out','keep/c13.out'):
            for o in out:
                if o[2]==f: print('  known',o[:3])
        for o in out[:8]:
            r=max(rots(plan,o[3]),key=lambda z:z[0]); print('  ',o[:3],'best rotation',r[:5])
        open('clsc-%s.txt'%name.split()[1],'w').write('\n'.join('%d|%s|%s|%s'%(o[0][0],o[1],o[2],o[3]) for o in out[:40]))
