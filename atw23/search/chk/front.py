import re,sys
from collections import Counter
R='12345678'
def ap(r,pl):
    r=list(r); i=1
    while i<=8:
        if str(i) in pl: i+=1
        else: r[i-1],r[i]=r[i],r[i-1]; i+=2
    return ''.join(r)
def pns(s):
    out=[]
    for p in re.findall(r'-|\d+',s.replace('.',' ')):
        if p=='-': out.append(''); continue
        q=set(p)
        if min(map(int,p))%2==0: q.add('1')
        if max(map(int,p))%2==1: q.add('8')
        out.append(''.join(sorted(q)))
    return out
def lead(h):
    x=R; rows=[x]
    for q in h+h[-2::-1]: x=ap(x,q); rows.append(x)
    return rows
def front(h):
    rows=lead(h); off=[r for r in rows if r.index('1')>1]   # treble above 2nds: 24 rows
    pairs=[frozenset(r[:2]) for r in off]
    return len(set(pairs)), max(Counter(pairs).values()), len({b for r in off for b in r[:2]})
if __name__=='__main__':
    t=open('/tmp/atw23/compositions.md').read()
    for part in re.split(r'\n(?=## \d)',t)[1:]:
        ms=re.findall(r'^\| ([A-Z]) \| ([a-m]) \| (\S+)',part,re.M); print(part.split('\n')[0]); st=[]
        for a,g,p in ms:
            n,m,b=front(pns(p))
            if n==1: st.append(a)
            if part.startswith('## 5'): print('  ',a,g,p,'pairs on front',n,'longest pair',m,'bells',b)
        print('   static fronts:',len(st),''.join(st),' pair counts',sorted(Counter(front(pns(p))[0] for _,_,p in ms).items()))
