# Turns a line from e18f into methods, lead head groups and calls, and rings it from the calling alone
import sys; sys.path.insert(0,'.')
from ringbobs import *
def parse(line):
    a,b=line.split(' # '); f=a.split('|'); gs=[]
    for w in f[1:]:
        c,i,r=w.split(); c=[ORD[int(x)] for x in c.split(',')]; i=int(i); r=int(r); gs.append((c,[k for k in range(7) if i>>k&1],[k for k in range(7) if r>>k&1]))
    calls=[]
    for x in b.split():
        l,q=x.split(':'); l=int(l); q=frozenset(ORD[int(c)] for c in q.split(',')); o,k=(BOB[l,q],'---') if (l,q) in BOB else (SIN[l,q],'ss') if (l,q) in SIN else (None,None)
        if o is None: raise SystemExit('mixed calls need their order')
        calls.append((l,o,k))
    return gs,calls,f[0]
def cycles(ins):
    a=ins[0]
    for p in permutations(ins[1:]):
        o=(a,)+p; yield {x:o[(i+1)%len(o)] for i,x in enumerate(o)}
def methods(gs): # (group number, class, lead heads by position)
    return [(n,j,tuple(c[(l+j)%7] for l in range(7))) for n,(c,i,r) in enumerate(gs) for j in i]
def order(gs,arr): # lead head order 1 to 6, and 6 more for an 8ths place lead end
    return [(j-arr[n][j])%7+(6 if arr[n][j] in gs[n][2] else 0) for n,j,_ in methods(gs)]
def ring18(ms,od,calls,start):
    at={(c,l):i for i,(_,_,m) in enumerate(ms) for l,c in enumerate(m)}; kind={(c,l):k[z] for l,q,k in calls for z,c in enumerate(q)}
    x=first=LH[start]; heads=[]; ends=[]; work=set(); seq=[]
    while True:
        i=at[WHERE[x]]; heads.append(x); work|={(i,b,x.index(b)) for b in x[1:]}; n=comp(x,PL[(od[i]-1)%6+1]); pl='18' if od[i]>6 else '12'; e=ap(n,pl); ends.append(e); k=kind.get(WHERE[n],'')
        if k and od[i]>6: return None
        seq.append((i,k)); x=ap(e,{'-':'14','s':'1234','':pl}[k])
        if x==first or len(heads)>170: break
    return dict(round=x==first,leads=len(set(heads)),ends=len(set(ends)),both=len(set(heads)|set(ends)),work=len(work),methods=len({i for i,_ in seq}),bobs=sum(k=='-' for _,k in seq),singles=sum(k=='s' for _,k in seq),changes=sum(a[0]!=b[0] for a,b in zip(seq,seq[1:])),eighths=sum(o>6 for o in od),seq=seq,heads=heads)
if __name__=='__main__':
    rng=random.Random(4)
    for f in sys.argv[1:]:
        for line in open(f):
            gs,calls,t=parse(line); ms=methods(gs); arr=[rng.choice(list(cycles(i))) for _,i,_ in gs]; od=order(gs,arr); r=ring18(ms,od,calls,(ms[0][2][0],0)); print(t,{k:v for k,v in r.items() if k not in('seq','heads')} if r else 'a call after an 8ths place method')
            print('   groups of methods',[len(i) for _,i,_ in gs],'8ths place in groups',[len(x) for _,_,x in gs],'most leads of a method in one course',max(max(Counter(m).values()) for *_,m in ms),'courses',len({c for *_,m in ms for c in m}))
