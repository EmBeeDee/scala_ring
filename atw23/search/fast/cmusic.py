# Average music of a course for each of the 120 coursing orders, relative to rounds, from random methods in the tables
import sys,random
sys.path.insert(0,'.')
R='12345678'
from itertools import permutations
def sgn(c): return sum(c[i]>c[j] for i in range(5) for j in range(i+1,5))%2
base=sgn('53246'); ALL=[''.join(p) for p in permutations('23456')]; ORD=[c for c in ALL if sgn(c)==base]+[c for c in ALL if sgn(c)!=base]
music={}
for l in open('rowmusic.txt'):
    r,t,f,q,m=l.split(); music[tuple(int(x)-1 for x in r)]=int(t)+int(f)
def comp(a,p): return tuple(a[i] for i in p)
H=tuple(int(x)-1 for x in '13527486'); PL=[tuple(range(8))]
for _ in range(6): PL.append(comp(PL[-1],H))
def head(co): r=dict(zip((5,3,2,4,6),co)); r.update({1:'1',7:'7',8:'8'}); return tuple(int(r[i])-1 for i in range(1,9))
def pl(s):
    r=list(range(8)); i=0
    while i<8:
        if str(i+1) in s: i+=1
        else: r[i],r[i+1]=r[i+1],r[i]; i+=2
    return tuple(r)
import re
paths=[]; random.seed(2)
lines=[l.split('|')[1].split() for l in open('f1.txt')]+[re.findall(r'^\| [A-Z] \| [a-m] \| (\S+)',t,re.M) for t in open('/tmp/atw23/compositions.md').read().split('\n## ')[1:]]
hs=sorted({h for l in lines for h in l}); random.shuffle(hs)
def pns(s): return [('' if p=='-' else p) for p in re.findall(r'-|\d+',s.replace('.',' '))]
def fix(p):
    q=set(p)
    if p and min(map(int,p))%2==0: q.add('1')
    if p and max(map(int,p))%2==1: q.add('8')
    return ''.join(q)
# rows are visited nearly evenly by all methods together, so use every row of a course which some method could ring at each lead
for h in hs[:400]:
    x=tuple(range(8)); rows=[x]; c=[fix(p) for p in pns(h)]
    for q in c+c[-2::-1]: x=comp(x,pl(q)); rows.append(x)
    paths.append(rows)
p12=pl('12')
with open('cmusic.txt','w') as f:
    for co in ORD:
        a=b=0
        for l in range(7):
            hd=comp(head(co),PL[l])
            for rows in paths:
                for r in rows:
                    z=comp(hd,r); a+=music[z]; b+=music[comp(p12,z)]   # p12 is its own inverse: the same rows relabelled from the lead end
        f.write('%s %.4f %.4f\n'%(co,a/len(paths),b/len(paths)))
print(len(hs),'methods used'); L=[l.split() for l in open('cmusic.txt')]; print('best forward',sorted(((float(x[1]),x[0]) for x in L),reverse=True)[:8]); print('best 23',sum(sorted((float(x[1]) for x in L),reverse=True)[:23]),'mean x23',23*sum(float(x[1]) for x in L)/120)
