"""Lays out a three-part block with one course put in, in one part only, as a CompLib grid with an extra row for it."""
import os,sys; HERE=os.path.dirname(os.path.abspath(__file__)); TOP=os.path.dirname(os.path.dirname(HERE)); sys.path[:0]=[HERE,os.path.join(TOP,'tools')]
import sys,re; 
from prover import prove,nxt,R; from complib import grid,PLACE,at,SYM
def lay(block,edge,ins,part):
    n=sum(c.isalpha() for c in block); e,ln,rep,atw,ld,_=prove(block,1); i=edge%n; h,m,c=ld[i]; calls=[x for x in ins if not x.isalpha()]
    k=next(k for k,v in PLACE.items() if v==at(h,m,calls[0])); cols,rows=grid(block); a=0; out=[]
    for r in rows:
        ms=r['m']; b=a+len(ms)
        if a<=i<b and k=='H':
            pos=[j for j,(x,y,z) in enumerate(ld) if a<=j<b and z]; before={}; after={}; it=iter(pos)
            for col in cols:
                for s in r['calls'].get(col,''):
                    if s=='p': return None
                    j=next(it); d=before if j<i else after; d[col]=d.get(col,'')+s
            before['H']=before.get('H','')+f'+{part}[{SYM[calls[0]]}]'; out.append((before,ms[:i+1-a])); out.append(({'H':f'+{part}[{SYM[calls[-1]]}]'},f'+{part}['+''.join(x for x in ins if x.isalpha())+']')); out.append((after,ms[i+1-a:]))
        else: out.append((r['calls'],ms))
        a=b
    return (cols,out) if k=='H' else None
if __name__=='__main__':
    L=open(sys.argv[1]).read().split('\n'); seen=0
    for x,b in zip(L[::2],L[1::2]):
        e,s=x.split(); n=sum(c.isalpha() for c in b); 
        if int(e)>=n: continue
        g=lay(b,int(e),s,1)
        if g is None: continue
        end=prove(b,1)[0]; print('part end',end,b,e,s); print('\t'.join(g[0])+'\tMethods')
        for c,m in g[1]: print('\t'.join(c.get(k,'') for k in g[0])+'\t'+m)
        full=''; seen+=1
        if seen==2: break
