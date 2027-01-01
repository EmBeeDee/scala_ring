# Can the leads of a tiled block be joined by calls into one round block?  Whole-course tilings use every (coursing order, lead position)
# slot once, so a calling is a choice of plain/bob/single at each lead end which permutes the slots; we want a single cycle.
import re,sys,time,random
from collections import Counter
sys.path.insert(0,'.')
R='12345678'
def ap(row,places):  # swap all but the places
    r=list(row); i=1
    while i<=8:
        if i in places: i+=1
        else: r[i-1],r[i]=r[i],r[i-1]; i+=2
    return ''.join(r)
def comp(a,p): return ''.join(a[int(c)-1] for c in p)
H1='13527486'
LH=[R]
for _ in range(6): LH.append(comp(LH[-1],H1))
def coset(ch): return [comp(ch,l) for l in LH]
def ch_of(co): # course head with this coursing order, tenors 7,8 home; co as "53246"
    d={'5':None}
    # rounds has coursing order 8 7 5 3 2 4 6: bell in coursing place i sits where that bell sits in rounds
    m={1:'1',7:'7',8:'8'}
    for a,b in zip('53246',co): m[int(a)]=b
    return ''.join(m[i] for i in range(1,9))
P,B,Si={1,2},{1,4},{1,2,3,4}
def succ(lh,order,call):
    """next lead head: plain lead head for the order, with the 12 at the lead end replaced by the call"""
    nxt=comp(lh,LH[order]); le=ap(nxt,P); return ap(le,call)
def load(want):
    out=[]
    for l in open('blocks12.txt'):
        g,cyc,rest=l.split(' ',2); sets=[s.split(',') for s in rest.split()]
        if want(g,int(cyc)): out.append((g,int(cyc),sets))
    return out
def analyse(g,sets):
    slot={}
    for m,(o,s) in enumerate(zip(g,sets)):
        for p,co in enumerate(s): slot[comp(ch_of(co),LH[p])]=(m,'abcdef'.index(o)+1,co,p)
    n=len(slot)
    nx={}
    for lh,(m,o,co,p) in slot.items():
        nx[lh]={k:succ(lh,o,c) for k,c in (('p',P),('b',B),('s',Si))}
    return slot,nx
if __name__=='__main__':
    bl=load(lambda g,c: True); print(len(bl),'blocks')
    st=Counter()
    for g,c,sets in bl[:]:
        slot,nx=analyse(g,sets)
        assert len(slot)==84
        assert all(v['p'] in slot for v in nx.values())
        inb=sum(v['b'] in slot for v in nx.values()); ins=sum(v['s'] in slot for v in nx.values())
        # joinable components
        par={x:x for x in slot}
        def f(x):
            while par[x]!=x: x=par[x]
            return x
        for a,v in nx.items():
            for k in 'pbs':
                if v[k] in slot: par[f(a)]=f(v[k])
        st[(inb,ins,len({f(x) for x in slot}))]+=1
    for k,v in sorted(st.items()): print('leads with a bob that stays in the block %d, single %d, joined groups of leads %d: %d blocks'%(k+(v,)))
