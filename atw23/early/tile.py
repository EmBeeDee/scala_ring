import re,sys,itertools,random,time
from collections import Counter
pats=[re.findall(r'\b\d{5}\b',l.split(' n = ')[0]) for l in open('groups.txt') if l.startswith('Solution')]
def even(p): return sum(p[i]>p[j] for i in range(len(p)) for j in range(i+1,len(p)))%2==0
START='53246'
def relabel(co,m): return ''.join(m[c] for c in co)
def placed(fixpos):
    """every placement of every course set which stays inside the 12 coursing orders with bell 6 at index fixpos"""
    allc=[''.join(p) for p in itertools.permutations('23456')]
    out=[]
    for pt in pats:
        for img in allc:
            m=dict(zip(START,img))
            if not even([START.index(c) for c in img]): continue
            s=tuple(relabel(c,m) for c in pt)
            if all(c[fixpos]=='6' for c in s): out.append(s)
    return sorted(set(out))
def orders_ok(sol,maxn=1,rnd=None,limit=200000,want=None):
    """lead head orders 1..6 for the methods so that no two leads in a coursing order have the same following lead head"""
    at={}
    for i,s in enumerate(sol):
        for p,c in enumerate(s): at.setdefault(c,{})[p]=i
    n=len(sol); used={c:[None]*7 for c in at}; o=[0]*n; res=[]; nodes=[0]
    leads=[[(c,p) for p,c in enumerate(s)] for s in sol]
    def dfs(k):
        nodes[0]+=1
        if nodes[0]>limit or len(res)>=maxn: return
        if k==n:
            if len(set(o))>1: res.append(tuple(o))
            return
        ch=list(range(1,7)); rnd and rnd.shuffle(ch)
        for v in ch:
            done=[]; ok=True
            for c,p in leads[k]:
                q=(p+v)%7
                if used[c][q] is not None: ok=False; break
                used[c][q]=k; done.append((c,q))
            if ok: o[k]=v; dfs(k+1)
            for c,q in done: used[c][q]=None
    dfs(0); return res,nodes[0]
if __name__=='__main__':
    for fp in range(5):
        P=placed(fp); print('6 in coursing place',fp+1,'placements',len(P))
        if not P: continue
        cos=sorted({c for s in P for c in s}); items=[(c,p) for c in cos for p in range(7)]
        idx={it:i for i,it in enumerate(items)}
        opts=[sum(1<<idx[(c,p)] for p,c in enumerate(s)) for s in P]
        by=[[j for j,o in enumerate(opts) if o>>i&1] for i in range(len(items))]
        full=(1<<len(items))-1; count=0; nodes=0; sols=[]; t0=time.time()
        def dfs(used,ch):
            global count,nodes
            nodes+=1
            if used==full: count+=1; sols.append(tuple(ch)); return
            if time.time()-t0>8 : return
            best=None
            for i in range(len(items)):
                if not used>>i&1:
                    a=[j for j in by[i] if not opts[j]&used]
                    if best is None or len(a)<len(best): best=a
                    if len(a)<2: break
            for j in best: ch.append(j); dfs(used|opts[j],ch); ch.pop()
        dfs(0,[]); print('  coursing orders',len(cos),'tilings',count,'nodes',nodes,'%.1fs'%(time.time()-t0),'(cut short)' if time.time()-t0>8 else '(all)')
        good=0; ex=Counter(); rnd=random.Random(1); t1=time.time(); n=0
        for s in rnd.sample(sols,min(len(sols),3000)):
            if time.time()-t1>8: break
            n+=1; r,_=orders_ok([P[j] for j in s],50,None,20000)
            if r:
                good+=1
                for o in r: ex[tuple(sorted(Counter('abcdef'[x-1] for x in o).items()))]+=1
        print('  tried',n,'tilings: with mixed lead head groups',good)
        for k,v in sorted(ex.items(),key=lambda kv:-len(kv[0]))[:6]: print('    ',v,' '.join(a+str(b) for a,b in k))
    # the balanced tilings with 6 last
    P=placed(4); cos=sorted({c for s in P for c in s}); items=[(c,p) for c in cos for p in range(7)]; idx={it:i for i,it in enumerate(items)}
    opts=[sum(1<<idx[(c,p)] for p,c in enumerate(s)) for s in P]; by=[[j for j,o in enumerate(opts) if o>>i&1] for i in range(len(items))]; full=(1<<len(items))-1; sols=[]
    def dfs2(used,ch):
        if used==full: sols.append(tuple(ch)); return
        best=None
        for i in range(len(items)):
            if not used>>i&1:
                a=[j for j in by[i] if not opts[j]&used]
                if best is None or len(a)<len(best): best=a
        for j in best: ch.append(j); dfs2(used|opts[j],ch); ch.pop()
    dfs2(0,[])
    f=open('blocks12.txt','w'); mix=Counter()
    for s in sols:
        for o in orders_ok([P[j] for j in s],400,None,60000)[0]:
            g=''.join('abcdef'[x-1] for x in o); k=tuple(sorted(Counter(g).items())); mix[k]+=1
            # does every coursing order come round as one 7-lead course?
            at={}
            for i,j in enumerate(s):
                for p,c in enumerate(P[j]): at.setdefault(c,{})[p]=o[i]
            cyc=0
            for c in at:
                left=set(range(7))
                while left:
                    p=min(left); cyc+=1
                    while p in left: left.remove(p); p=(p+at[c][p])%7
            f.write(g+' '+str(cyc)+' '+' '.join(','.join(P[j]) for j in s)+'\n')
    print('mixes using at least five groups:'); 
    for k,v in mix.items():
        if len(k)>=5: print('  ',v,' '.join(a+str(b) for a,b in k))
    print('different mixes',len(mix))
