# variety.py [NUMBER...]: how many different sections, by place notation, the methods of each composition have; the change where the treble moves on is counted apart
import sys,re; sys.path.insert(0,'.'); sys.path.insert(0,'nov')
from places import *
from itertools import combinations
def txt(c):
    s=''
    for a in c: s+=a if a=='-' or not s or s[-1]=='-' else '.'+a
    return s
def secs(h): c=half(h); return [txt(c[i:i+3]) for i in (0,4,8,12)]
def ends(h): c=half(h); return [c[i] for i in (3,7,11,15)]
def load():
    t=open('/tmp/atw23/../src/test/scala/net/snowtiger/spliced/atw/anneal/ProvedCompositions.scala').read(); b=t[t.index('val MythicalBeasts'):]; a=[h for h in ' '.join(re.findall(r'"([^"]*)"',b)[:6]).split() if len(half(h))==16][:23]
    A={0:list(zip([chr(97+i) for i in range(23)],a))}
    for s in re.split(r'^## (?=\d+\.)',MD,flags=re.M)[1:]: A[int(s.split('.')[0])]=[(r[0],re.search(r'\| ([-\d.]{12,}) \|',r[1])[1]) for r in re.findall(r'^\| ([A-Z]) (\|.*)$',s,re.M)]
    return A
if __name__=='__main__':
    A=load(); want=[int(x) for x in sys.argv[1:]] or sorted(A)
    for n in want:
        T=A[n]; assert len(T)==23; S={a:secs(h) for a,h in T}; E={a:ends(h) for a,h in T}; print('==','Mythical Beasts' if n==0 else 'comp %d %s'%(n,ON.get(n,'')))
        for i in range(4):
            c=Counter(s[i] for s in S.values()); print('  section %d: %2d different, once only %2d |'%(i+1,len(c),sum(v==1 for v in c.values())),', '.join('%s x%d'%x for x in c.most_common(5)),'| then',Counter(e[i] for e in E.values()).most_common(3))
        print('  openings of two sections: %d different; all sections together %d different; pairs of methods sharing 3 sections: %s'%(len({tuple(s[:2]) for s in S.values()}),sum(len({s[i] for s in S.values()}) for i in range(4)),[a+b for a,b in combinations(S,2) if sum(x==y for x,y in zip(S[a],S[b]))>=3]))
