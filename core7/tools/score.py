"""Proves each composition given (one per line, [varied courses] and {changed stretch} marked) and counts its music from the best starting lead."""
import sys,re,os
sys.path.insert(0,os.path.dirname(os.path.abspath(__file__)))
from prover import *
from collections import Counter
RUNS={''.join(p) for i in range(5) for p in (R[i:i+4],R[i:i+4][::-1])}
def music(r):
    return ((r[:4] in RUNS)+(r[4:] in RUNS), (r[4:] in('5678','8765'))+(r[:4] in('5678','8765')), r[4:]=='6578', r[4:] in('2468','3468'))
def tokens(t): return re.findall(r"[\[{]*[A-Z][\]]*[-']?",re.sub(r'[ |}]','',t))
def bare(t): return re.sub(r'[\[\]{} |]','',t)
def score(t):
    e,l,f,a,ld,rows=prove(bare(t),1); ms=[m for _,m,_ in ld]; n=len(ms); com=sum(ms[i]!=ms[i-1] for i in range(1,n)); c=Counter(ms)
    best=None
    for i,(h,_,_) in enumerate(ld):
        inv=tr2(h); tot=[sum(x) for x in zip(*(music(''.join(inv[ch] for ch in r)) for r in rows))]; k=(h[6:]=='78',tot[0]+tot[2]+tot[3])
        if best is None or k>best[0]: best=(k,i,tot)
    dev=re.search(r'\{(.*?)\}',t); d=len(re.findall('[A-Z]',dev.group(1))) if dev else 0
    lr=max(len(x.group()) for x in re.finditer(r'(.)\1*',''.join(ms)))
    return dict(round=e==R,length=l,repeats=f,atw=len(a),com=com,longest=lr,balance=100*min(c.values())//max(c.values()),counts=''.join(f'{k}{c[k]} ' for k in sorted(c)).strip(),bobs=sum(x[2]=='-' for x in ld),singles=sum(x[2]=="'" for x in ld),changed=d,start=best[1],runs=best[2][0],r56=best[2][1],s65=best[2][2],queens=best[2][3])
def tr2(h): return {c:R[i] for i,c in enumerate(h)}
if __name__=='__main__':
    seen=set(); out=[]
    for f in sys.argv[1:]:
        for line in open(f):
            if re.match(r'  [\[{]*[A-Z]',line) and bare(line) not in seen: seen.add(bare(line.strip())); out.append((score(line.strip()),line.strip()))
    out.sort(key=lambda x:-(x[0]['com']+x[0]['runs']/4))
    for s,t in out: print(s); print('  ',t)
