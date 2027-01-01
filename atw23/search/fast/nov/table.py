# table.py PKL [WHERE]: unbeaten sets of a ranked batch on music, method music, dull methods, stiffness and falseness
import pickle,sys
sys.path[:0]=['nov','.']
from pick import lead,mm
from statistics import median
o=pickle.load(open(sys.argv[1],'rb')); rows=[]
for n,x in enumerate(o):
    own=[sum(mm[r] for r in lead(a)[:16]) for a in x[-1].split()]; t=x[0]
    rows.append((t[1],t[2],t[3],t[0],t[4],median(own),sum(v<22 for v in own),t[5],t[6],x[1],x[13],x[15],x[9],n))
key=lambda r:(r[0]+r[1],r[2],r[4],-r[6],-r[10]/4,-r[11]/10,not r[12])
P=[r for r in rows if not any(s is not r and all(a>=b for a,b in zip(key(s),key(r))) and key(s)!=key(r) for s in rows)]
print(len(rows),'sets; 5678 8765 runs est method median under22 openings sections peal stiff false library index'); seen=set()
for r in sorted(P,key=lambda r:-(r[3]/2+(r[0]+r[1]+r[2])*.6+r[4]*.1-.3*r[10]-.1*r[11])):
    k=(r[0]+r[1],r[2],round(r[4]/6),r[6])
    if k in seen: continue
    seen.add(k); print(*r)
    if len(seen)>=22: break
