# cont.py PKL [SHOW]: contenders in a ranked batch with the commonest first and second sections; unbeaten ones only
import pickle,sys
sys.path[:0]=['.','nov']
from collections import Counter
from variety import secs
from pick import lead,mm
o=pickle.load(open(sys.argv[1],'rb')); R=[]
for n,x in enumerate(o):
    h=x[-1].split(); t=x[0]; c=[Counter(secs(a)[j] for a in h).most_common(1)[0][1] for j in (0,1)]; own=[sum(mm[r] for r in lead(a)[:16]) for a in h]
    R.append(((t[1]+t[2]+t[3],t[0],t[4],-x[13],-x[15],-c[1],t[6]),(t[1],t[2],t[3]),sum(v<22 for v in own),t[5],c[0],n))
f=lambda k:(k[0],k[1]/4,k[2]/8,k[3]/2,k[4]/6,k[5])
P=[r for r in R if not any(s is not r and all(a>=b-1e-9 for a,b in zip(f(s[0]),f(r[0]))) and s[0]!=r[0] for s in R)]
P.sort(key=lambda r:-(r[0][0]+r[0][1]/8+r[0][2]/10+.4*r[0][3]+.1*r[0][4]+2*r[0][5])); print(len(R),'sets',len(P),'unbeaten: 5678/8765/runs est mm stiff false second sections | dull openings first index')
last=None; k=0
for r in P:
    z=(r[1],r[0][5],r[0][2]//10)
    if z==last: continue
    last=z; print(r[1],r[0][1],r[0][2],-r[0][3],-r[0][4],-r[0][5],r[0][6],'|',*r[2:]); k+=1
    if k>=12: break
