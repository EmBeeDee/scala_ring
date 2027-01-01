"""Anneals the methods of a peal with one inserted course and one course differing by part, keeping the calling and the two substitutions, for truth, all the work and music."""
import os,sys; HERE=os.path.dirname(os.path.abspath(__file__)); TOP=os.path.dirname(os.path.dirname(HERE)); sys.path[:0]=[HERE,os.path.join(TOP,'tools')]
import sys,re,random,math,time,itertools; from prover import nxt,leadrows,R; from score import RUNS; from collections import Counter,defaultdict
WI={(m,b,p):i for i,(m,b,p) in enumerate(itertools.product('BCESYLO',range(2,9),range(1,9)))}
LC={}
def lead(h,m):
    k=(h,m)
    if k not in LC:
        rs=leadrows(h,m); w=0
        for b in range(2,9): w|=1<<WI[m,b,h.index(str(b))+1]
        LC[k]=(frozenset(int(r) for r in rs),w,sum(r[4:]=='5678' for r in rs),sum(r[:4]=='5678' for r in rs),sum((r[:4]=='8765')+(r[4:]=='8765') for r in rs),sum((r[:4] in RUNS)+(r[4:] in RUNS) for r in rs))
    return LC[k]
NX={}
def nx(h,m,c):
    k=(h,m,c)
    if k not in NX: NX[k]=nxt(h,m,c)
    return NX[k]
SW={}
def swaps(ms,c):
    k=(len(ms),c)
    if k not in SW:
        d=defaultdict(list)
        for t in itertools.product('BCESYLO',repeat=k[0]):
            h=R
            for i,m in enumerate(t): h=nx(h,m,c if i==k[0]-1 else None)
            d[h].append(t)
        SW[k]=d
    h=R
    for i,m in enumerate(ms): h=nx(h,m,c if i==len(ms)-1 else None)
    return SW[k][h]
def parse(z):
    """block as [methods list, call] by section, the hole's section, its fill in each part, and the inserted course with its part and the lead it follows"""
    ps=[p.strip() for p in z.split('|') if p.strip()]; ins=None; out=[]; holes=[]
    for k,p in enumerate(ps):
        m=re.search(r"\['([A-Z]+)'\]",p)
        if m: ins=[k,len(re.sub('[^A-Z]','',p[:m.start()])),list(m[1])]; p=p[:m.start()]+p[m.end():]
        m=re.search(r'\{([A-Z]+)\}',p); holes.append(list(m[1])); at=len(re.sub('[^A-Z]','',p[:m.start()])); out.append(p[:m.start()]+'?'*7+p[m.end():])
    assert out[0]==out[1]==out[2]; tok=re.findall(r"([A-Z?])([-']?)",out[0]); return [t[0] for t in tok],[t[1] or None for t in tok],at,holes,ins
def seq(S):
    ms,cs,at,holes,ins=S; o=[]
    for k in range(3):
        for i,(m,c) in enumerate(zip(ms,cs)):
            if at<=i<at+7: m=holes[k][i-at]
            last=ins[0]==k and i==ins[1]-1
            o.append((m,"'" if last else c))
            if last: o+=[(x,None) for x in ins[2][:-1]]+[(ins[2][-1],"'")]
    return o
def judge(S):
    h=R; q=seq(S); L=[]
    for m,c in q: L.append(lead(h,m)); h=nx(h,m,c)
    if h!=R: return None
    n=32*len(L); rep=n-len(set().union(*(x[0] for x in L))); w=0
    for x in L: w|=x[1]
    mis=343-bin(w).count('1'); ms=[m for m,_ in q]; cnt=Counter(ms); com=sum(a!=b for a,b in zip(ms,ms[1:])); lng=max(len(list(g)) for _,g in itertools.groupby(ms)); lo=min(cnt.get(m,0) for m in 'BCESYLO')
    b,f,r,u=(sum(x[i] for x in L) for i in (2,3,4,5))
    v=2*b+1.2*f+.8*r+.25*u+.1*com+.1*min(55,100*lo/max(cnt.values()))-max(0,lng-5)+1.5*min(15,lo)
    return v,rep,mis,dict(length=n,back=b,front=f,rev=r,runs=u,com=com,longest=lng,leads=dict(sorted(cnt.items(),key=lambda x:x[1])))
def text(S):
    ms,cs,at,holes,ins=S; ps=[]
    for k in range(3):
        o=''
        for i,(m,c) in enumerate(zip(ms,cs)):
            if i==at: o+='{'
            o+=holes[k][i-at] if at<=i<at+7 else m
            if i==at+6: o+='}'
            if ins[0]==k and i==ins[1]-1: o+="['"+''.join(ins[2])+"']"
            o+=c or ''
        ps.append(o)
    return ' | '.join(ps)+' |'
def move(S,rnd):
    ms,cs,at,holes,ins=S; ms=ms[:]; holes=[h[:] for h in holes]; ins=[ins[0],ins[1],ins[2][:]]; n=len(ms); x=rnd.random()
    for _ in range(1+(rnd.random()<.35)):
        if x<.6:
            while True:
                k=rnd.choice((1,2,2,3,3,4)); i=rnd.randrange(n-k+1)
                if any(at<=j<at+7 for j in range(i,i+k)) or any(cs[j] for j in range(i,i+k-1)) or i<ins[1]<i+k: continue
                break
            c=cs[i+k-1]
            if ins[1]==i+k and c is None: c=None
            ms[i:i+k]=rnd.choice(swaps(ms[i:i+k],c))
        else:
            p=rnd.randrange(3) if x<.97 else 3; a=holes[p] if p<3 else ins[2]; k=rnd.choice((2,3,3,4)); i=rnd.randrange(8-k); c=cs[at+6] if p<3 and i+k==7 else ("'" if i+k==7 else None); a[i:i+k]=rnd.choice(swaps(a[i:i+k],c))
        x=rnd.random()
    return ms,cs,at,holes,ins
if __name__=='__main__':
    seeds=[l.split(' : ')[-1].strip() for l in open(sys.argv[1])]; rnd=random.Random(int(sys.argv[2])); T=float(sys.argv[3]); out=open(sys.argv[4],'w'); t0=time.time(); best=0; n=0; found={}
    each=float(sys.argv[5])
    while time.time()-t0<T:
        z=rnd.choice(seeds); S=parse(z); j=judge(S); a=time.time(); sc=lambda j:j[0]-1.2*min(j[1],40)*.5-6*j[2]-.02*j[1]; cur=sc(j)
        while time.time()-a<each and time.time()-t0<T:
            temp=4*(1-(time.time()-a)/each)**1.5+.35; N=move(S,rnd); k=judge(N); n+=1
            if k is None: continue
            s=sc(k)
            if s>=cur or rnd.random()<math.exp((s-cur)/temp): S,cur=N,s
            if k[1]==k[2]==0 and k[0]>best-3:
                y=text(N)
                if y not in found: found[y]=k; out.write(f'{k[0]:.2f} : {y}\n'); out.flush()
                if k[0]>best: best=k[0]; print(f'{time.time()-t0:.0f}s {best:.1f} {k[3]}',flush=True)
    print(n,'tried;',len(found),'kept')
