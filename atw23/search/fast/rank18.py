# rank18.py DIR MAXSAME PER_START: the most musical ways to give lead head groups to the plan in DIR
import sys,heapq; sys.path.insert(0,'.')
from plan18 import *
d,same,per=sys.argv[1],int(sys.argv[2]),int(sys.argv[3]); gs,calls,t=parse(open(d+'/line.txt').read().strip()); ms=methods(gs); at={(n,j):p for p,(n,j,_) in enumerate(ms)}; X=[list(map(float,l.split())) for l in open(d+'/table.out')]
R=len(X[0])-1; ch=[]
for n,(_,ins,fr) in enumerate(gs):
    q=[]
    for a in cycles(ins):
        e=[(at[n,j],(j-a[j])%7+(6 if a[j] in fr else 0)) for j in ins]; rows=[X[p*12+g-1] for p,g in e]
        if all(r[0]>50 for r in rows): q.append((e,[sum(r[s+1] for r in rows) for s in range(R)]))
    ch.append(q)
print('usable cycles in each group',[len(q) for q in ch]); out=[]
for s in range(R):
    top=[sorted(((v[s],e) for e,v in q),key=lambda z:-z[0])[:26] for q in ch]; got=[]
    for a in top[0]:
        for b in top[1]:
            for c in top[2]:
                for e in top[3]:
                    got.append((a[0]+b[0]+c[0]+e[0],a[1],b[1],c[1],e[1]))
    k=0
    for z in heapq.nlargest(20000,got,key=lambda z:z[0]):
        al=sorted(sum(z[1:],[]))
        if max(Counter((g-1)%6 for _,g in al).values())<=same: out.append((z[0],s,al)); k+=1
        if k>=per: break
out.sort(key=lambda z:-z[0]); open(d+'/best.txt','w').write(''.join('%.1f %d %s\n'%(v,s,' '.join('%d:%d'%x for x in al)) for v,s,al in out)); print(len(out),'arrangements; best',[(round(v),s) for v,s,_ in out[:5]])
