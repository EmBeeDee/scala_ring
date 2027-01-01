import sys,re,ast
from parts import *
seen={}
for f in sys.argv[1:]:
    for l in open(f):
        if l.startswith('  ') and l.count('|')==3: seen[l.strip()]=1
o=[]
for t in seen:
    d=report(t); p=[re.findall(r"[A-Z][-']?",bare(x)) for x in t.split('|') if x.strip()]; o.append((sum(x!=y for x,y in zip(p[0],p[1])),d,t))
print(len(o),'peals; all true:',all(d['round'] and d['repeats']==0 and d['atw']==343 for _,d,_ in o)); print('leads where parts 1 and 2 differ:',sorted(Counter(k for k,_,_ in o).items()))
for k,d,t in sorted(o,key=lambda x:(x[0]*6-x[1]['balance']/2-x[1]['runs']/4-x[1]['com']/6))[:7]: print(k,'differ',d['length'],'runs',d['runs'],'56/65',d['r56'],d['s65'],'com',d['com'],'long',d['longest'],'bal',d['balance'],d['ends'][:2],d['counts']); print('  ',t)
