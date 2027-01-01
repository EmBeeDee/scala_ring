# stats23.py: the same figures for the written 23-method group peals and for chosen sets not yet written down
import sys,re,statistics as st; sys.path[:0]=['.','cls','nov']
from itertools import groupby
from collections import Counter
from multiprocessing import Pool
import score, variety as V
from places import sect
from pick import kind,lead,mm
from names import name as lib
from line import line,false_heads
from detail import *
def figures(t,M,H,own,calls):
    ms={a:pns(h) for a,h in H.items()}; x,rows=ring(M,ms); assert x==R and len(set(rows))==5152
    c=cnt(rows); S=[V.secs(h) for h in H.values()]; runs=[len(list(g)) for _,g in groupby(a for a,_ in M)]; me=sorted(sum(mm[r] for r in lead(h)[:16]) for h in H.values())
    leads=len({min(tuple(rows[32*k:32*k+32]),tuple(rows[32*k:32*k+32][::-1])) for k in range(161)})
    return (t,'est',cl(rows),'5678/8765/6578/runs',c['5678'],c['8765'],c['6578'],c['4'],'peal %d/%d'%(sum(mu[r][0] for r in rows),sum(mu[r][1] for r in rows)),'com',len(runs)-1,'longest',max(runs),'calls',calls,'method',sum(me),'median',st.median(me),'under 22:',sum(x<22 for x in me),'best',me[-1],'stiff',sum(line(h,own[a])[2] for a,h in H.items()),'false',sum(false_heads(h,own[a]) for a,h in H.items()),'sections',[len({q[j] for q in S}) for j in range(4)],sum(len({q[j] for q in S}) for j in range(4)),'-56- second',sum(q[1]=='-56-' for q in S),'delight',sum(kind(h)>0 for h in H.values()),'library',[lib(h,own[a])[0][0] for a,h in H.items() if lib(h,own[a])],'leads',leads)
def written(n):
    C=score.call(n); Z=score.meths(n); t=open('/tmp/atw23/compositions.md').read().split('\n## %d.'%n)[1].split('\n## ')[0]; G=Counter(re.findall(r'^\| [A-W] \| (\w) \|',t,re.M))
    M=[(a,{'':Z[a][1],'-':'14','s':'1234'}[c]) for a,c in C]; return figures('comp %d'%n,M,{a:h for a,(h,_) in Z.items()},{a:e for a,(_,e) in Z.items()},dict(Counter(c for _,c in C)))+(dict(G),)
def unwritten(job):
    t,plan,files,want=job; p=open(plan).read().strip(); g=Counter(re.findall(r'[A-W]([a-m])',p.split()[0]))
    for f in files:
        for l in open(f):
            m=re.match(r'\d+s (\d+) ',l)
            if not m or int(m[1])!=want[0]: continue
            hs=l.split('|')[1].split(); M=max(rots(p,' '.join(hs)),key=lambda z:z[0]+z[2])[5]; names=sorted({a for a,_ in M}); own={a:e for a,e in M if e in('12','18')}; r=figures(t,M,dict(zip(names,hs)),own,dict(Counter(e for _,e in M)))
            if (r[4],r[5],r[7])==want[1:4] and r[26]==want[4]: return r+(dict(g),)
    return t,'not found'
J=[('unsaved 1','night/g/g23.txt',['night/g/b0.out'],(904,32,22,163,110)),('unsaved 2','night/g/g23.txt',['night/g/b1.out'],(835,34,24,164,143)),
   ('M16 most musical','c3/p2.txt',['v23/M16a.out'],(873,30,22,169,100)),('M16 no library','c3/p2.txt',['v23/M16a.out','v23/M16b.out'],(843,29,22,176,103)),('M17b no library','v23/v078.txt',['v23/M17b.out'],(870,36,13,166,132))]
if __name__=='__main__':
    with Pool(6) as p:
        a=p.map_async(written,(15,16,17,23,25),1); b=p.map_async(unwritten,J,1)
        for r in a.get()+b.get(): print(*r)
