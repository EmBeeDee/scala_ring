# detail.py: CompLib-style counts of every saved set on the Mythical Beasts plan with two 8ths place methods, as laid out in composition 13
import sys; sys.path.insert(0,'.')
from clsc import *
from collections import Counter
def cnt(rows):
    c=Counter()
    for r in rows:
        for q in (r[:4],r[-4:]):
            if q in('5678','8765','6578'): c[q]+=1
            d={int(b)-int(a) for a,b in zip(q,q[1:])}
            if d=={1} or d=={-1}: c['4']+=1
        c['b']+=r[-4:] in('5678','8765')
    return c
if __name__=='__main__':
    plan=open('g0/p2.txt').read().strip(); seen={}
    for f in 'keep/c12.out keep/c13.out keep/G2.out long/H142.out long/H42.out'.split():
        for l in open(f): seen.setdefault(l.split('|')[1].strip(),(l.split('|')[0].strip(),f))
    M=best(plan,next(iter(seen)))[0][3]; names=sorted({a for a,_ in M}); out=[]
    for h,(i,f) in seen.items():
        ms={a:pns(x) for a,x in zip(names,h.split())}; x,rows=ring(M,ms); assert x==R and len(set(rows))==5152
        c=cnt(rows); out.append((cl(rows),c['5678'],c['8765'],c['6578'],c['4'],c['b'],i,f,h))
    out.sort(key=lambda z:(-z[0],z[6])); print('CompLib 5678 8765 6578 runs4 back')
    for o in out:
        if 'keep/c1' in o[7]: print('KNOWN',o[:8])
    print('-- at least 46 of 5678+8765 and 177 runs, best estimate'); k=0
    for o in out:
        if o[1]+o[2]>=46 and o[4]>=177: print(o[:8]); k+=1
        if k==14: break
    print('-- highest estimates'); last=None; k=0
    for o in out:
        if o[:5]!=last: print(o[:8]); last=o[:5]; k+=1
        if k==14: break
