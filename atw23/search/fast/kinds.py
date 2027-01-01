import sys,time; sys.path.insert(0,'.')
from big import *
kind=sys.argv[1]; rng=random.Random(2); t0=time.time()
for most in (2,4):
    tl={}; dud=0; done=[]; seen=0
    for line in sorted((l for l in open('plans56.txt') if l.split()[3]==kind),key=lambda l:-float(l.split()[0])):
        f=line.split(); v,s=float(f[0]),int(f[1])
        if done and s>=min(x[1] for x in done): continue
        if time.time()-t0>(22 if most==2 else 45): break
        seen+=1; bl=[frozenset(x.split(',')) for x in f[4:7]]; S=frozenset().union(*bl)
        for b in bl:
            if b not in tl: tl[b]=tiling(b,rng,most,6) is not None
        if not all(tl[b] for b in bl): dud+=1; continue
        j=join56(S,rng,150)
        if not j: continue
        n=Counter(k for k,_,_ in j[1]); done.append((v,2*j[0],'%.1f with %d bobs, %d+%d singles'%(v,3*n['-'],2*n['s'],2*n['x'])))
    print(kind,'at most',most,'leads of a method in a course:',[x[2] for x in done][:5],'(looked at',seen,', no sharing-out',dud,')',flush=True)
