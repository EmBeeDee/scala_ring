import sys,re; sys.path.insert(0,'.')
from collections import Counter
from back import turn
R='12345678'
def ap(r,pl):
    r=list(r); i=1
    while i<=8:
        if str(i) in pl: i+=1
        else: r[i-1],r[i]=r[i],r[i-1]; i+=2
    return ''.join(r)
def pns(s):
    o=[]
    for p in re.findall(r'-|\d+',s.replace('.',' ')):
        if p=='-': o.append(''); continue
        q=set(p)
        if min(map(int,p))%2==0:q.add('1')
        if max(map(int,p))%2==1:q.add('8')
        o.append(''.join(q))
    return o
mu={}
for l in open('rowmusic.txt'):
    r,t,f,q,m=l.split(); mu[r]=(int(t),int(f))
def ringall(plan,hs):
    g,l=plan.split(' '); grp=dict(re.findall(r'(.)(.)',g)); L=re.findall(r'([A-Z])([-s]?)',l); ms={a:pns(h) for a,h in zip(sorted(grp),hs.split())}
    out=[]
    for j in range(len(L)):
        x=R; rows=[]
        for a,c in L[j:]+L[:j]:
            h=ms[a]
            for q in h+h[-2::-1]: rows.append(x); x=ap(x,q)
            rows.append(x); x=ap(x,{'-':'14','s':'1234','':'12'}[c])
        assert x==R and len(set(rows))==5152
        heads=rows[::32]; t=sum(mu[r][0] for r in rows); f=sum(mu[r][1] for r in rows)
        # the pair of bells never moved by a call
        moved=set(); 
        for i,(a,c) in enumerate(L[j:]+L[:j]):
            if c: le=rows[32*i+31]; moved|=set(le[1:4]) if c=='-' else set(le[2:4])
        out.append((t,f,j,''.join(sorted(set(R[1:])-moved))))
    return sorted(out,reverse=True)
if __name__=='__main__':
    for l in open(sys.argv[1]):
        p,h=l.strip().split('|'); o=ringall(p,h); print([x for x in o[:6]],' tenors 7,8 fixed:',[x for x in o if x[3]=='78'][:3])
