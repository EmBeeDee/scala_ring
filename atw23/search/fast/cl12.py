# cl12.py PLANTXT LINEFILE OUT: lays a peal out as a CompLib calling grid with a Methods column, and rings the grid back to prove it
import sys; sys.path.insert(0,'.')
import itertools
from show18 import *
PLACE={'W':7,'M':6,'H':8}; plan=open(sys.argv[1]).read().strip(); hs=open(sys.argv[2]).readline().split('|')[1].strip(); b,_=best(plan,hs); M=b[3]; names=sorted({a for a,_ in M}); H=dict(zip(names,hs.split())); ms={a:pns(h) for a,h in H.items()}; own=ends(M)
def lead_(x,a,e):
    for q in ms[a]+ms[a][-2::-1]: x=ap(x,q)
    return ap(x,e)
SYM={'14':'-','1234':'s'}; x=R; cs=[]; start=0; heads=[R]
for i,(a,e) in enumerate(M):
    if e in SYM:
        p=lead_(heads[i],a,e).index('8')+1; k=next(k for k,v in PLACE.items() if v==p); skip=sum(lead_(heads[j],M[j][0],e).index('8')+1==p for j in range(start,i)); cs.append((k,'p'*skip+SYM[e],i)); start=i+1
    heads.append(lead_(heads[i],a,e))
assert heads[-1]==R and len(set(heads))==161
bestg=None
for cols in itertools.permutations('WMH'):
    if cols[-1]!='H': continue
    rows=[]; last=9
    for k,s,i in cs:
        j=cols.index(k)
        if j<last or last==2: rows.append({})
        r=rows[-1]; r[k]=r.get(k,'')+s; r['end']=i; last=j
    if bestg is None or len(rows)<len(bestg[1]): bestg=(cols,rows)
cols,rows=bestg; a=0
for r in rows: r['m']=''.join(m for m,_ in M[a:r['end']+1]); a=r['end']+1; r['head']=heads[a]
if a<161: rows.append({'m':''.join(m for m,_ in M[a:]),'head':R})
q=[(k,c) for r in rows for k in cols for c in r.get(k,'')]; x=R; seen=[]; every=[]
for m in ''.join(r['m'] for r in rows):
    e=own[m]
    if q:
        k,c=q[0]; call={'-':'14','s':'1234'}[c if c!='p' else next(y for _,y in q if y!='p')]
        if lead_(x,m,call).index('8')+1==PLACE[k]:
            q.pop(0)
            if c!='p': e=call
    seen.append((m,e))
    for p in ms[m]+ms[m][-2::-1]: every.append(x); x=ap(x,p)
    every.append(x); x=ap(x,e)
print('the grid rings back to the same peal:',seen==[tuple(z) for z in M] and x==R and not q and len(set(every))==5152,'| calls passed over',sum(s.count('p') for _,s,_ in cs),'|',len(rows),'rows')
print('  '.join(cols)); [print(' '.join('%-5s'%r.get(k,'') for k in cols),r['head'][1:],r['m']) for r in rows]
open(sys.argv[3]+'.tsv','w').write('\n'.join('\t'.join(r.get(k,'') for k in cols)+'\t'+r['m'] for r in rows)+'\n')
open(sys.argv[3]+'-methods.txt','w').write(''.join('%s\t%s,%s\t%s\n'%(a,H[a],own[a],'Delight' if kind(H[a]) else 'Surprise') for a in names)); print(open(sys.argv[3]+'-methods.txt').read())
F=[r for r in every[1:]+[R]]; f=lambda t:sum(1 for r in F if r.endswith(t)); g=lambda t:sum(1 for r in F if r.startswith(t)); print('5678s front/back',g('5678'),f('5678'),'| 8765s',g('8765'),f('8765'),'| 6578s back',f('6578'))
