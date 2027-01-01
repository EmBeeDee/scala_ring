# grid.py SECTION: the calling of a composition as CompLib's W M H grid, with each course's methods, checked by ringing it back from the grid alone
import sys,re; sys.path[:0]=['.','cls']
from collections import defaultdict
import score
from detail import pns,ap,ring,R,mu
ORD=sys.argv[2]; n=int(sys.argv[1]); C=score.call(n); Z=score.meths(n); H={a:h for a,(h,_) in Z.items()}; LE={a:e for a,(_,e) in Z.items()}; ms={a:pns(h) for a,h in H.items()}
M=[(a,{'':LE[a],'-':'14','s':'1234'}[c]) for a,c in C]; x,rows=ring(M,ms); assert x==R and len(set(rows))==5152
heads=[rows[32*k+32] if k<160 else R for k in range(161)]; POS={7:'W',6:'M',8:'H'}
def plainpos(k): # where the tenor would be after a plain lead
    a,_=M[k]; return ''.join(map(str,ap(rows[32*k+31],LE[a]))).index('8')+1
seq=[]; since=0
for k,(a,e) in enumerate(M):
    p=POS.get(plainpos(k))
    if e in('14','1234'):
        missed=[POS.get(plainpos(j)) for j in range(since,k)]; assert p and p not in missed,(k,a,p,missed); seq.append((k,p,'-' if e=='14' else 's')); since=k+1
G=[]; cur=None
for k,p,c in seq:
    if cur is None or ORD.index(p)<ORD.index(cur['last']) : cur={'W':'','M':'','H':'','last':p,'end':k}; G.append(cur)
    cur[p]+=c; cur['last']=p; cur['end']=k
st=0
for g in G: g['m']=''.join(a for a,_ in M[st:g['end']+1]); st=g['end']+1
G.append({'W':'','M':'','H':'','m':''.join(a for a,_ in M[st:])})
f=lambda s:'' if not s else s if len(s)==1 or 's' in s else str(len(s))
for g in G: print('%2s %2s %2s  %s'%(f(g['W']),f(g['M']),f(g['H']),g['m']))
print(len(G),'rows',sum(len(g['m']) for g in G),'leads',len(seq),'calls')
cs=defaultdict(lambda: defaultdict(int))
json=[(f(g['W']),f(g['M']),f(g['H']),g['m']) for g in G]; import json as J; open('nov/grid%d%s.json'%(n,ORD),'w').write(J.dumps(json))
# each method's leads as coursing orders: the five inside bells, read from the tenors
def order(r):
    r=''.join(map(str,r)); c=[r[i] for i in (1,3,5,7,6,4,2)]; i=c.index('8'); c=c[i:]+c[:i]; return ''.join(c)
by=defaultdict(set)
for k,(a,_) in enumerate(M): by[a].add(order(rows[32*k]))
gr=defaultdict(list)
for a in sorted(by): gr[frozenset(by[a])].append(a)
print('courses in all',len(set().union(*by.values()))); print({''.join(sorted(b for b in by if by[b]<=set().union(*(by[z] for z in g)))):len(set().union(*(by[z] for z in g))) for g in [list(x) for x in ('ABCDEF','GHIJKL','MNOPQR','STUVW')]})
