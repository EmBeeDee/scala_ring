"""Lays out a composition as a CompLib calling grid (position of the tenor after each call) with a Methods column, and proves the grid by ringing it back."""
import sys,itertools
from prover import *
from score import bare,score
PLACE={'B':3,'V':5,'M':6,'W':7,'H':8}
SYM={'-':'-',"'":'s'}
def at(h,m,c): return nxt(h,m,c).index('8')+1
def calls(t):
    """each call as (position, symbols with a p for every time that position is passed over, lead number)"""
    ld=prove(bare(t),1)[4]; out=[]; start=0
    for i,(h,m,c) in enumerate(ld):
        if c:
            k=next(k for k,v in PLACE.items() if v==at(h,m,c)); skip=sum(at(a,b,c)==PLACE[k] for a,b,_ in ld[start:i]); out.append((k,'p'*skip+SYM[c],i)); start=i+1
    return ld,out
def grid(t):
    ld,cs=calls(t); used=[k for k in PLACE if any(c[0]==k for c in cs)]; best=None
    for cols in itertools.permutations(used):
        if cols[-1]!='H': continue
        rows=[]; last=9
        for k,s,i in cs:
            j=cols.index(k)
            if j<last or last==len(cols)-1: rows.append({'calls':{},'end':i})
            r=rows[-1]; r['calls'][k]=r['calls'].get(k,'')+s; r['end']=i; last=j
        if best is None or len(rows)<len(best[1]): best=(cols,rows)
    cols,rows=best; a=0
    for r in rows: r['m']=''.join(m for _,m,_ in ld[a:r['end']+1]); a=r['end']+1; h,m,c=ld[r['end']]; r['head']=nxt(h,m,c)
    if a<len(ld): rows.append({'calls':{},'m':''.join(m for _,m,_ in ld[a:]),'head':R})
    return cols,rows
def ring(cols,rows):
    """rings the grid: each call is made the next time it puts the tenor in its position"""
    q=[(k,c) for r in rows for k in cols for c in r['calls'].get(k,'')]; h=R; out=''
    ms=''.join(r['m'] for r in rows); pend=None
    for m in ms:
        c=None
        if q:
            k,x=q[0]; call={'-':'-','s':"'"}.get(x) or {'-':'-','s':"'"}[next(y for _,y in q if y!='p')]
            if at(h,m,call)==PLACE[k]: q.pop(0); c=None if x=='p' else call
        out+=m+(c or ''); h=nxt(h,m,c)
    return out,q
if __name__=='__main__':
    t=open(sys.argv[1]).read().strip(); cols,rows=grid(t)
    lines=[' '.join('%-4s'%k for k in cols)+' %-10s %s'%('','Methods')]+[' '.join('%-4s'%r['calls'].get(k,'') for k in cols)+' %-10s %s'%(r['head'],r['m']) for r in rows]; print('\n'.join(lines))
    back,left=ring(cols,rows); s=score(back); print(len(rows),'rows; rings back to the same composition:',back==bare(t),'calls left:',len(left)); print({k:s[k] for k in('length','repeats','atw','round','com','bobs','singles')})
    open(sys.argv[2],'w').write('\t'.join(cols)+'\tMethods\n'+'\n'.join('\t'.join(r['calls'].get(k,'') for k in cols)+'\t'+r['m'] for r in rows)+'\n')
