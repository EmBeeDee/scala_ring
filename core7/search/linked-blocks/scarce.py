"""Lists peals by how many leads the least-rung method has (up to a fair share), then by worth."""
import os,sys; HERE=os.path.dirname(os.path.abspath(__file__)); TOP=os.path.dirname(os.path.dirname(HERE)); sys.path[:0]=[HERE,os.path.join(TOP,'tools')]
import sys,re,collections; from view import study
R=[]; seen=set(); fair=int(sys.argv[2])
for f in sys.argv[3:]:
    for l in open(f):
        l=l.strip()
        if l.count('|')==3 and l not in seen:
            seen.add(l); d=study(l)
            if d: c=collections.Counter(re.findall('[BCESYLO]',l)); R.append((min(c.values()),d['worth'],d,c,l))
            else: print('NOT PROVED')
R.sort(key=lambda x:(-min(x[0],fair),-x[1])); print(len(R),'least-rung counts',sorted(collections.Counter(r[0] for r in R).items()))
for r in R[:int(sys.argv[1])]: print({k:v for k,v in r[2].items()},dict(r[3])); print('  ',r[4])
