import os,sys; HERE=os.path.dirname(os.path.abspath(__file__)); TOP=os.path.dirname(os.path.dirname(HERE)); sys.path[:0]=[HERE,os.path.join(TOP,'tools')]
import sys; from prover import M,app,tr,R
from collections import Counter
# only the places of the 7th and 8th matter, so each step is looked up
S={}
def step(p,m,c):
    k=(p,m,c)
    if k not in S:
        lh=['x']*8; lh[p[0]-1]='7'; lh[p[1]-1]='8'; e=tr(''.join(lh),M[m][0][-1]); x=app(e,{None:M[m][1],'-':{1,4},"'":{1,2,3,4}}[c]); S[k]=(x.index('7')+1,x.index('8')+1)
    return S[k]
def tenors(z):
    p=(7,8); w=set(); i=0
    while i<len(z):
        m=z[i]; c=z[i+1] if i+1<len(z) and z[i+1] in "-'" else None; i+=2 if c else 1
        w.add((m,7,p[0])); w.add((m,8,p[1])); p=step(p,m,c)
    return w
ALL={(m,b,q) for m in M for b in (7,8) for q in range(2,9)}
if __name__=='__main__':
    out=[]; h=Counter(); g=Counter()
    for f in sys.argv[2:]:
        for l in open(f):
            v,w,z=l.split(); v=int(v); w=float(w); lack=ALL-tenors(z); e=('E',7,4) in lack; h[(e,min(v,6))]+=1
            if not e: out.append((v,-w,z,len(lack)))
            for x in lack: g[x]+=1
    print('lacks it / pieces short:',sorted(h.items())); out.sort(); print('have it',len(out)); print(g.most_common(8))
    for o in out[:8]+sorted(out,key=lambda x:x[0]*3+x[1])[:8]: print(o[0],-o[1],o[3],o[2])
    open(sys.argv[1],'w').writelines(f'{o[0]} {-o[1]} {o[2]}\n' for o in out)
