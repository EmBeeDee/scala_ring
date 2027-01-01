import sys; sys.path.insert(0,'.')
from ringbobs import *
def loadbig(line):
    a,b=line.split(' # '); ms=[tuple(ORD[int(x)] for x in p.split(',')) for p in a.split('|')[1].split()]
    calls=[(int(x.split(':')[0]),BOB[int(x.split(':')[0]),frozenset(ORD[int(c)] for c in x.split(':')[1].split(','))],'---') for x in b.split()]
    return ms,calls
if __name__=='__main__':
    rng=random.Random(5)
    for n,line in enumerate(open('big-plans.txt')):
        ms,calls=loadbig(line); S={c for m in ms for c in m}; gs=groupsN(ms,rng); print(n,len(ms),'methods',len(S),'courses; most leads of a method in one course',sorted(Counter(max(Counter(m).values()) for m in ms).items()),'music of courses',tuple(score(S)),end=' ')
        if not gs: print('no groups found'); continue
        seq=ringm(ms,gs,calls,(sorted(S)[0],0)); print('| rung: comes round, different leads, work, methods',check(ms,gs,seq,(sorted(S)[0],0))[:4],'bobs',sum(k=='-' for _,k in seq),'changes',sum(a[0]!=b[0] for a,b in zip(seq,seq[1:])),'groups',''.join(sorted('abcdef'[g-1] for g in gs)))
