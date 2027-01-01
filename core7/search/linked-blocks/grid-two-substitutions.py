"""Lays out a peal with one inserted course and one course differing by part as a CompLib grid in the fewest rows, and proves it by ringing it back part by part."""
import os,sys; HERE=os.path.dirname(os.path.abspath(__file__)); TOP=os.path.dirname(os.path.dirname(HERE)); sys.path[:0]=[HERE,os.path.join(TOP,'tools')]
import sys; F=sys.argv[1]; out=sys.argv[2]; sys.argv=['x']; from tune_two_substitutions import *; from complib import PLACE,at; from prover import nxt,prove,R
z=open(F).read().strip().split(' : ')[-1]; S=parse(z); ms,cs,ho,holes,ins=S; whole=''.join(re.sub(r"[^A-Z'-]",'',p) for p in text(S).split('|')); inv={v:k for k,v in PLACE.items()}; sym={'-':'-',"'":'s'}
ev=[]; h=R; a=0
for i,(m,c) in enumerate(zip(ms,cs)):
    m=holes[0][i-ho] if ho<=i<ho+7 else m
    if i==ins[1]-1: ev.append((inv[at(h,m,"'")],f'+{ins[0]+1}[ss]',i,1))
    if c: ev.append((inv[at(h,m,c)],sym[c],i,0))
    h=nxt(h,m,c)
def cell(a,b):
    o=''; i=a
    while i<=b:
        if i==ho: o+=f"±2|3[{''.join(holes[0])},+2[{''.join(holes[1])}]+3[{''.join(holes[2])}]]"; i+=7
        else: o+=ms[i]; i+=1
        if i==ins[1]: o+=f"+{ins[0]+1}[{''.join(ins[2])}]"
    return o
best=None
for cols in itertools.permutations(PLACE):
    if cols[-1]!='H': continue
    rows=[]; last=9
    for k,s,i,_ in ev:
        j=cols.index(k)
        if j<last or last==4: rows.append([{},i])
        rows[-1][0][k]=rows[-1][0].get(k,'')+s; rows[-1][1]=i; last=j
    if best is None or len(rows)<len(best[1]): best=(cols,rows)
cols,rows=best; cols=[k for k in cols if any(k in r[0] for r in rows)]; G=[]; a=0
for c,i in rows: G.append((c,cell(a,i))); a=i+1
assert a==len(ms)
def forpart(s,p):
    s=re.sub(r'±2\|3\[(\w+),\+2\[(\w+)\]\+3\[(\w+)\]\]',lambda m:m[p],s); return re.sub(r'\+(\d)\[([\w-]+)\]',lambda m:m[2] if int(m[1])==p else '',s)
h=R; o=''; heads=[]
for p in (1,2,3):
    q=[(k,c) for r,_ in G for k in cols for c in forpart(r.get(k,''),p)]
    for m in forpart(''.join(x for _,x in G),p):
        c=None
        if q and at(h,m,{'-':'-','s':"'"}[q[0][1]])==PLACE[q[0][0]]: c={'-':'-','s':"'"}[q.pop(0)[1]]
        o+=m+(c or ''); h=nxt(h,m,c)
    heads.append(h); assert not q,(p,q)
print('grid rings the same peal:',o==whole,'part heads',heads); assert o==whole
t='\t'.join(cols)+'\tMethods\n'+'\n'.join('\t'.join(r.get(k,'') for k in cols)+'\t'+m for r,m in G)+'\n'; print(t); open(out,'w').write(t)
