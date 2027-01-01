# ringhyb.py FILE...: rings the plans found by hyb from their calling alone, with one lead head group for the whole courses and every order of the part courses
import sys; sys.path.insert(0,'.')
from plan18 import *
def parsehyb(line):
    a,b=line.split(' # '); t,p,w=a.split('|'); c,i,f=p.split(); c=[ORD[int(x)] for x in c.split(',')]; i=int(i); f=int(f)
    gs=[(c,[k for k in range(7) if i>>k&1],[k for k in range(7) if f>>k&1])]; W=[tuple(ORD[int(x)] for x in m.split(',')) for m in w.split()]
    calls=[]
    for x in b.split():
        l,q=x.split(':'); q=frozenset(ORD[int(z)] for z in q.split(',')); calls.append((int(l),BOB[int(l),q],'---'))
    return gs,W,calls,t
if __name__=='__main__':
    for f in sys.argv[1:]:
        for line in open(f):
            gs,W,calls,t=parsehyb(line); part=methods(gs); good=[]
            for g in range(1,7):
                for cyc in cycles(gs[0][1]):
                    ms=part+[(1,j,m) for j,m in enumerate(W)]; od=order(gs,[cyc])+[g]*len(W); r=ring18(ms,od,calls,(W[0][0],0))
                    if r and r['round'] and r['leads']==161 and r['both']==322 and r['work']==1127: good.append((g,r,od[:len(part)]))
            print(t,'courses',len({c for m in W for c in m}|set(gs[0][0])),'| most leads of a method in one course',max(max(Counter(m).values()) for m in W),'| ways that work',len(good))
            if good: print('  ',{k:v for k,v in good[0][1].items() if k not in('seq','heads')},'lead head orders of the part group',sorted({tuple(x[2]) for x in good})[:4])
