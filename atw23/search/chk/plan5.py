# Works out how the whole-course plan fits together, from its text alone
import re,sys
from collections import defaultdict,Counter
src=open('/tmp/atw23/../src/main/scala/net/snowtiger/spliced/atw/anneal/AtwPlan.scala').read()
b=src[src.index('val WholeCourses'):]; parts=re.findall(r'"([^"]*)"',b)[:3]; g,t=''.join(parts).split(' ')
R='12345678'
def ap(r,pl):
    r=list(r); i=1
    while i<=8:
        if str(i) in pl: i+=1
        else: r[i-1],r[i]=r[i],r[i-1]; i+=2
    return ''.join(r)
def comp(a,p): return ''.join(a[int(c)-1] for c in p)
H='13527486'; PL=[R]
for _ in range(6): PL.append(comp(PL[-1],H))
def cl(row):
    for l,p in enumerate(PL):
        inv=[0]*8
        for i,c in enumerate(p): inv[int(c)-1]=i
        ch=''.join(row[inv[i]] for i in range(8))
        if ch[6:]=='78' : 
            # coursing order of the course head, tenors first: bells coursing after 8 7 ...
            x=[]; pos=[7,5,3,2,4,6]  # places in coursing order for a course head
            return ''.join(ch[p-1] for p in (5,3,2,4,6)),l
    return None
def sign(co): return sum(co[i]>co[j] for i in range(5) for j in range(i+1,5))%2
grp=dict(re.findall(r'(.)(.)',g)); x=R; rec=[]
for a,c in re.findall(r'([A-Z])([-s]?)',t):
    co,l=cl(x); rec.append((a,c,co,l)); o='abcdef'.index(grp[a])+1
    x=ap(ap(comp(x,PL[o]),'12'),{'-':'14','s':'1234','':'12'}[c])
base=sign('53246')
print('comes round',x==R,'leads',len(rec),'calls',Counter(c for _,c,_,_ in rec))
at={(co,l):a for a,c,co,l in rec}; M=defaultdict(dict)
for (co,l),a in at.items(): M[a][l]=co
courses=sorted({co for co,_ in at}); print('courses',len(courses),'positive',sum(sign(c)==base for c in courses))
# closed blocks of methods and courses
blocks=[]; left=set(M)
while left:
    ms={min(left)}
    while True:
        cs={co for m in ms for co in M[m].values()}; n={a for (co,l),a in at.items() if co in cs}
        if n==ms: break
        ms=n
    blocks.append((sorted(ms),sorted(cs))); left-=ms
for ms,cs in blocks:
    print('\nBLOCK',''.join(ms),'groups',' '.join(m+grp[m] for m in ms),'courses',len(cs),'sign','+' if sign(cs[0])==base else '-')
    for m in ms: print('  ',m,grp[m],' '.join(M[m][l] for l in range(7)),' distinct',len(set(M[m].values())))
    for co in cs:
        ls=[at[co,l] for l in range(7)]; seq=[]; l=0; cyc=[]; seen=set()
        for s in range(7):
            if s in seen: continue
            c='' ; l=s
            while l not in seen: seen.add(l); c+=at[co,l]; l=(l+'abcdef'.index(grp[at[co,l]])+1)%7
            cyc.append(c)
        print('  ',co,''.join(ls),' plain course rings:',' / '.join(cyc))
# Q sets of calls
rows=[]; x=R; q=defaultdict(list)
for i,(a,c,co,l) in enumerate(rec):
    n=rec[(i+1)%len(rec)]
    if c: 
        o='abcdef'.index(grp[a])+1; q[c].append((co,(l+o)%7,n[2],n[3]))
for c in '-s':
    left=q[c][:]; print('\nQ sets',repr(c))
    while left:
        a=left.pop(0); s=[a]
        while True:
            nx=[z for z in left if z[0]==s[-1][2] and z[1]==s[-1][1]]
            if not nx: break
            s.append(nx[0]); left.remove(nx[0])
        print('  before lead',s[0][1],' -> '.join(z[0] for z in s),'closes',s[-1][2]==s[0][0],['+-'[sign(z[0])!=base] for z in s])
