# coverof.py: how many ways the leads of each known 23-course set can be used, and the rough music of the set
import sys
C=[l.split() for l in open('cmusic.txt')]; name=[c[0] for c in C]; ix={n:i for i,n in enumerate(name)}; Mf=[float(c[1]) for c in C]; Mb=[float(c[2]) for c in C]
def rel(c,x):
    q=dict(zip(name[x],'53246')); return ix[''.join(q[z] for z in name[c])]
pl=[]
for l in open('../chk/placements.txt'):
    p=list(map(int,l.split()))
    if max(p.count(c) for c in p)<=2: pl.append((p,sum(1<<c for c in set(p))))
for line in open('big-plans.txt'):
    s=int(line.split()[1]); n={}
    for p,m in pl:
        if m&~s==0:
            for l,c in enumerate(p): n[c,l]=n.get((c,l),0)+1
    cs=[c for c in range(60) if s>>c&1]; e=sum(1/n[c,l] if (c,l) in n else 3 for c in cs for l in range(7))
    b=max(max(sum(Mf[rel(c,x)] for c in cs),sum(Mb[rel(c,x)] for c in cs)) for x in cs)
    print('%.2f cover, %d usable ways, rough music %.1f'%(e,sum(m&~s==0 for _,m in pl),b),sorted(name[c] for c in cs)[:6])
