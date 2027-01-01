"""Proves peals whose parts may have different numbers of sections, and gives their music and variety."""
import os,sys; HERE=os.path.dirname(os.path.abspath(__file__)); TOP=os.path.dirname(os.path.dirname(HERE)); sys.path[:0]=[HERE,os.path.join(TOP,'tools')]
import sys,re; from prover import prove,R; from score import RUNS; from collections import Counter
def stats(z):
    t=re.sub(r"[^BCESYLO'-]",'',z); e,n,rep,a,ld,rows=prove(t,1); ms=[x[1] for x in ld]; c=lambda i,w:sum(r[i:i+4]==w for r in rows); m=Counter(ms)
    return dict(ok=e==R and rep==0 and len(a)==343,length=n,distinct=len(rows),work=len(a),back=c(4,'5678'),front=c(0,'5678'),rev=c(0,'8765')+c(4,'8765'),runs=sum((r[:4] in RUNS)+(r[4:] in RUNS) for r in rows),com=sum(ms[i]!=ms[i-1] for i in range(1,len(ms))),longest=max(len(x.group()) for x in re.finditer(r'(.)\1*',''.join(ms))),balance=100*min(m.values())//max(m.values()),leads=dict(sorted(m.items(),key=lambda x:x[1])))
def val(d): return 2*d['back']+1.2*d['front']+.8*d['rev']+.25*d['runs']+.1*d['com']+.1*min(55,d['balance'])-1.0*max(0,d['longest']-5)
def rotations(z):
    """the same peal started from each home course where the tenors are home and a call or part end falls"""
    t=re.sub(r"[^BCESYLO'-]",'',z); tok=re.findall(r"[A-Z][-']?",t); out=set()
    for i in range(len(tok)):
        if i==0 or tok[i-1][-1] in "-'":
            r=''.join(tok[i:]+tok[:i])
            if tok[-1][-1] in "-'" or i==0: out.add(r)
    return out
if __name__=='__main__':
    L=[]
    for f in sys.argv[2:]:
        for l in open(f):
            z=l.split(' : ')[-1].strip(); L.append((stats(z),z))
    print(len(L),'peals;',sum(d['ok'] for d,_ in L),'proved'); L.sort(key=lambda x:-val(x[0]))
    for d,z in L[:int(sys.argv[1])]: print(d,'%.1f'%val(d)); print('  ',z)
