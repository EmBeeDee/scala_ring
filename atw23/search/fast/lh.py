import re
from collections import defaultdict
LH={'13527486':'ag','15738264':'bh','17856342':'cj','18674523':'dk','16482735':'el','14263857':'fm'}
def ch(row,p):
    r=list(row);i=0
    pl=[] if p in'-x' else [int(c) for c in p]
    while i<8:
        if i+1 in pl: i+=1
        else: r[i],r[i+1]=r[i+1],r[i]; i+=2
    return ''.join(r)
def toks(s): return re.findall(r'-|\d+',s)
def code(pn,le):
    t=toks(pn)
    assert len(t)==16-1+0 or len(t)==16, (len(t),pn)
    row='12345678'
    for p in t+t[-2::-1]+[le]: row=ch(row,p)
    return LH[row][0 if le=='12' else 1],row
sec=None;d=defaultdict(dict)
for l in open('compositions.md'):
    m=re.match(r'## (\d+)\.',l)
    if m: sec=int(m[1])
    m=re.match(r'\| ([A-W]) \| (\w) \| (\S+) \| (\d+) \| (\w+)',l)
    if m and sec in(11,12,13): d[sec][m[1]]=(m[2],m[3],m[4],m[5])
for n in d:
    g=defaultdict(list);bad=0
    for k,(c,pn,le,cl) in d[n].items():
        r,row=code(pn,le); bad+=r!=c; g[r].append(k+('*' if cl=='Delight' else ''))
    print(n,len(d[n]),'mismatches',bad)
    for c in sorted(g): print('  ',c,len(g[c]),' '.join(g[c]))
