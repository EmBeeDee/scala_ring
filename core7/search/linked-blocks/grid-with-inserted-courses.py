import os,sys; HERE=os.path.dirname(os.path.abspath(__file__)); TOP=os.path.dirname(os.path.dirname(HERE)); sys.path[:0]=[HERE,os.path.join(TOP,'tools')]
import sys; sys.argv=['x']; 
from prove_uneven_parts import *; from complib import PLACE,at
from prover import nxt,R
ps=[re.sub(r'\s','',p) for p in open(TOP+'/peals/T.txt').read().split('|')[:3]]
rot=[p[2:]+"B'" for p in ps]; whole=''.join(ps); r1=whole[2:]+whole[:2]
print('as filed ',{k:v for k,v in stats(whole).items() if k!='leads'}); print('one later',{k:v for k,v in stats(r1).items() if k!='leads'})
G=[({'H':'s'},'B'),({'M':'s','H':'s'},'OBBLEOB'),({'W':'-','H':'+2[ss]'},'OOBOSSY+2[ELLEELE]'),({'W':'-'},'SE'),({'M':'s','H':'-'},'BOBS'),({'M':'ss','B':'-','H':'-s-'},'EEESLOBOBBOB±3[OBO,BOL]'),({'M':'+3[ss]','B':'-','W':'ss','H':'s'},'L+3[EELLELO]OBBO±2|3[CCYYSYS,+2[CYCCCCC]+3[YSCCYYY]]O')]
def forpart(s,p):
    s=re.sub(r'±2\|3\[(\w+),\+2\[(\w+)\]\+3\[(\w+)\]\]',lambda m:m[p],s); s=re.sub(r'±(\d)\[(\w+),(\w+)\]',lambda m:m[3] if int(m[1])==p else m[2],s); return re.sub(r'\+(\d)\[([\w-]+)\]',lambda m:m[2] if int(m[1])==p else '',s)
h=R; out=''; heads=[]
for p in (1,2,3):
    q=[(k,c) for r,_ in G for k in 'MBWH' for c in forpart(r.get(k,''),p)]
    for m in forpart(''.join(x for _,x in G),p):
        c=None
        if q:
            k,x=q[0]; call={'-':'-','s':"'"}[x]
            if at(h,m,call)==PLACE[k]: q.pop(0); c=call
        out+=m+(c or ''); h=nxt(h,m,c)
    heads.append(h); assert not q,(p,q)
print('grid rings the same peal:',out==whole,'part heads',heads)
if out==whole: open(TOP+'/peals/T-complib-3part.tsv','w').write('M\tB\tW\tH\tMethods\n'+'\n'.join('\t'.join(r.get(k,'') for k in 'MBWH')+'\t'+m for r,m in G)+'\n')
