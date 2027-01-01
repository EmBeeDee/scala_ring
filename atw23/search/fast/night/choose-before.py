# choose.py PLANTXT OUT...: unbeaten sets on CompLib estimate, key runs, method music, variety; no two library methods with the same first letter
import sys; sys.path.insert(0,'.'); sys.path.insert(0,'nov')
from detail import *
from names import name
from pick import kind
import variety as V
plan=open(sys.argv[1]).read().strip(); S={}
for f in sys.argv[2:]:
    for l in open(f): i,h=[x.strip() for x in l.split('|')]; S[h]=(i,f)
M=max(rots(plan,next(iter(S))),key=lambda z:z[0]+z[2])[5]; names=sorted({a for a,_ in M}); own={a:e for a,e in M if e in('12','18')}; out=[]; lib={}
for h,(i,f) in S.items():
    H=dict(zip(names,h.split())); nm=[]
    for a,x in H.items():
        k=(x,own[a])
        if k not in lib: r=name(x,own[a]); lib[k]=r[0][0] if r else ''
        if lib[k]: nm.append(lib[k])
    if len({x[0] for x in nm})<len(nm): continue
    ms={a:pns(x) for a,x in H.items()}; x,rows=ring(M,ms); assert x==R and len(set(rows))==5152
    c=cnt(rows); s=[V.secs(x) for x in H.values()]; v=[len({q[j] for q in s}) for j in range(4)]; big=max(Counter(q[0] for q in s).values()); big2=max(Counter(q[1] for q in s).values())
    b78=sum(('7' in p and '8' in p) for x in H.values() for p in V.half(x)[:15] if p!='-')
    out.append(((cl(rows),c['5678'],c['8765'],c['4'],int(i.split()[1]),v[0],sum(v)),'%d/%d'%(sum(mu[r][0] for r in rows),sum(mu[r][1] for r in rows)),'sections',v,'biggest',big,big2,'delight',sum(kind(x)>0 for x in H.values()),nm,'78s',b78,h))
val=lambda o:o[0][0]/2+(o[0][1]+o[0][2]+o[0][3])*.6+o[0][4]*.1
out.sort(key=lambda o:-val(o)); print(sys.argv[1],len(S),'sets,',len(out),'allowed'); print('CompLib 5678 8765 runs4 method openings sections')
P=[o for o in out if not any(p[0]!=o[0] and all(a>=b for a,b in zip(p[0],o[0])) for p in out)]
for t,L in (('no library methods',[o for o in out if not o[9]][:3]),('unbeaten',P[:9]),('most varied within 8',sorted([o for o in out if val(o)>val(out[0])-8],key=lambda o:(-o[0][5]*2-o[0][6],-val(o)))[:4])):
    print(' ',t)
    for o in L: print('   %.1f'%val(o),*o[:-1])
import pickle; pickle.dump(out,open('nov/choose-%s.pkl'%sys.argv[1].split('/')[-1][:-4],'wb'))
