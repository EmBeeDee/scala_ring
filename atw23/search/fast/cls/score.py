import re,sys,itertools
from collections import Counter
MD=open('/tmp/atw23/compositions.md').read()
def sec(n): return re.search(r'^## %d\..*?(?=^## |\Z)'%n,MD,re.S|re.M)[0]
def call(n):
    out=[]
    for l in re.search(r'```\n(.*?)```',sec(n),re.S)[1].splitlines():
        for m in re.finditer(r'([A-W])([-s]?)',l.split(None,1)[1].replace(' ','')): out.append((m[1],m[2]))
    return out
def meths(n): return {m[0]:(m[1],m[2]) for m in re.findall(r'^\| ([A-W]) \| \w \| (\S+) \| (\d+) \|',sec(n),re.M)}
def perm(p):
    r=list(range(8));i=0;pl=[] if p=='-' else [int(c) for c in p]
    while i<8:
        if i+1 in pl:i+=1
        else:r[i],r[i+1]=r[i+1],r[i];i+=2
    return r
P={}
def ap(row,p):
    q=P.get(p) or P.setdefault(p,perm(p)); return ''.join([row[i] for i in q])
def rows(calling,ms):
    row='12345678';out=[]
    for m,c in calling:
        pn,le=ms[m];t=re.findall(r'-|\d+',pn)
        for p in t+t[-2::-1]+[{'':le,'-':'14','s':'1234'}[c]]: row=ap(row,p);out.append(row)
    assert row=='12345678' and len(set(out))==len(out)==5152,(row,len(set(out)))
    return out
if __name__=='__main__':
    for n in (5,12,13):
        R=rows(call(n),meths(n))
        run=lambda s:all(int(b)-int(a)==1 for a,b in zip(s,s[1:])) or all(int(a)-int(b)==1 for a,b in zip(s,s[1:]))
        print(n,[(k,sum(run(r[:k]) for r in R),sum(run(r[-k:]) for r in R)) for k in (4,5,6,7)])
        print('  2 front',{s:sum(r[:2]==s for r in R) for s in('56','65')},'back',{s:sum(r[-2:]==s for r in R) for s in('56','65')})
        print('  crus b',sum(r[-2:]=='78' and set(r[4:6])<=set('456') for r in R),'87b',sum(r[-2:]=='87' and set(r[4:6])<=set('456') for r in R),'f',sum(r[:2]in('87','78') and set(r[2:4])<=set('456') for r in R),{x:sum(r[:2]==x and set(r[2:4])<=set('456') for r in R) for x in('87','78')})
        C=Counter()
        for r in R:
            for pos,s in(('f',r[:4]),('b',r[-4:])):
                if set(s)==set('5678'): C[pos+s]+=1
        print('  ',sorted(C.items()))
