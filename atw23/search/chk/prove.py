# Rings a printed composition with code that shares nothing with the search: prove.py LOG
import sys,re
R='12345678'
def ap(r,pl):
    r=list(r); i=1
    while i<=8:
        if str(i) in pl: i+=1
        else: r[i-1],r[i]=r[i],r[i-1]; i+=2
    return ''.join(r)
def pns(s): return re.findall(r'-|\d+',s.replace('.',' '))
def allpl(p):
    if p=='-': return ''
    s=set(p)
    # add implied external places
    lo=min(int(c) for c in s); hi=max(int(c) for c in s)
    if lo%2==0: s.add('1')
    if hi%2==1: s.add('8')
    return ''.join(s)
t=open(sys.argv[1]).read(); b=t[t.rindex(' changes of method'):]
ms={m[0]:[allpl(x) for x in pns(m[2])] for m in re.findall(r'^([A-Z]) ([a-m]) ([-\d.]+)$',b,re.M)}
grp=dict(re.findall(r'^([A-Z]) ([a-m]) ',b,re.M)); calls=''.join(re.findall(r'^\d{5}  ([A-Z\-s]+)$',b,re.M))
x=R; rows=[]; pieces=set(); chg=0; prev=None; lens={len(v) for v in ms.values()}
for a,c in re.findall(r'([A-Z])([-s]?)',calls):
    h=ms[a]; assert len(h)==16
    pieces|={(a,b2,p) for p,b2 in enumerate(x) if p}; chg+= prev is not None and a!=prev; prev=a
    full=h+h[-2::-1]
    for q in full: rows.append(x); x=ap(x,q)
    rows.append(x); x=ap(x,{'-':'14','s':'1234','':'12' if grp[a]<'g' else '18'}[c])
lines=set()
for a,h in ms.items():
    y=R; path=[y]
    for q in h+h[-2::-1]: y=ap(y,q); path.append(y)
    lines|={tuple(r.index(b2) for r in path) for b2 in '2345678'}
n5678=sum(r.endswith('5678') or r.startswith('5678') or r.endswith('8765') or r.startswith('8765') for r in rows)
print('methods',len(ms),'changes',len(rows),'different',len(set(rows)),'comes round',x==R,'work',len(pieces),'of 1127, leads',len(lines),'bobs',calls.count('-'),'singles',calls.count('s'),'changes of method',chg,'5678 rows',n5678)
