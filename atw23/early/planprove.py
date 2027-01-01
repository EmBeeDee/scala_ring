# Independent check of a plan: ring it call by call using only the lead head group letters, and check every lead head from scratch
import sys,re
from collections import Counter
R='12345678'
def ap(row,pl):
    r=list(row); i=1
    while i<=8:
        if i in pl: i+=1
        else: r[i-1],r[i]=r[i],r[i-1]; i+=2
    return ''.join(r)
def comp(a,p): return ''.join(a[int(c)-1] for c in p)
H='13527486'; PL=[R]
for _ in range(6): PL.append(comp(PL[-1],H))
def check(line):
    f=line.split('|'); ms=f[1].split(); tour=f[2].strip(); start=re.search(r'start (\d+):0',line).group(1)
    order=['abcdef'.index(m[0])+1 for m in ms]
    x=R; heads=[]; n=0
    for m,call in re.findall(r'([A-W])([-s]?)',tour):
        i=ord(m)-65; heads.append((i,x,call)); le=ap(comp(x,PL[order[i]]),{1,2}); x=ap(le,{'':{1,2},'-':{1,4},'s':{1,2,3,4}}[call]); n+=1
    ends=x==R; lhs=[h for _,h,_ in heads]; les=[ap(comp(h,PL[order[i]]),{1,2}) for i,h,_ in heads]
    atw=set((i,int(h[p])-1,p) for i,h,_ in heads for p in range(1,8))
    rows=lhs+les; back=[(h.index('7'),h.index('8')) for h in lhs]
    whole=Counter(co(h) for h in lhs)
    com=sum(heads[k][0]!=heads[k-1][0] for k in range(1,n))
    return dict(leads=n,round=ends,lead_rows_different=len(set(rows))==2*n,atw=len(atw),methods=len({i for i,_,_ in heads}),leads_each=set(Counter(i for i,_,_ in heads).values()),courses=len(whole),whole=set(whole.values()),bobs=sum(c=='-' for *_,c in heads),singles=sum(c=='s' for *_,c in heads),com=com,groups=''.join(sorted('abcdef'[o-1] for o in order))),heads
def co(h):
    order=[h[i-1] for i in (2,4,6,8,7,5,3)]; k=order.index('8'); o=order[k:]+order[:k]
    if o[1]!='7': o=[o[0]]+o[:0:-1]
    return ''.join(o)
if __name__=='__main__':
    L=[l for f in sys.argv[1:] for l in open(f)]; ok=0; res=[]
    for l in L:
        d,_=check(l); good=d['round'] and d['leads']==161 and d['lead_rows_different'] and d['atw']==1127 and d['methods']==23
        ok+=good; res.append((good,len(set(d['groups'])),-d['bobs']-d['singles'],d['com'],l,d))
    print('plans',len(L),'proved',ok); res.sort(key=lambda t:(-t[0],-t[1],-t[2],-t[3]))
    for t in res[:3]: print(t[5])
    print('group counts',Counter((t[1]) for t in res)); print('different sets of courses',len({frozenset(co(h) for _,h,_ in check(t[4])[1]) for t in res[:400]}))
    open('bestplans.txt','w').writelines(t[4] for t in res[:40])
