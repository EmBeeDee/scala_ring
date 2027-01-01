"""Proves the lowest states of a climb and lists the best, one for each pattern of calls: length, pieces missing, and leads of each method."""
import os,sys; HERE=os.path.dirname(os.path.abspath(__file__)); TOP=os.path.dirname(os.path.dirname(HERE)); sys.path[:0]=[HERE,os.path.join(TOP,'tools')]
import sys,re; from prover import prove,R; from collections import Counter
b={}
for f in sys.argv[2:]:
    L=sorted((float(l.split()[1]),l.split(' ',2)[2].strip()) for l in open(f) if l.startswith('STATE'))[:250]
    for sc,z in L:
        t=re.sub(r"[^BCESYLO'-]",'',''.join(z.split('|')[:3])); e,n,rep,atw,_,_=prove(t,1); k=(rep>0 or e!=R,343-len(atw)); key=re.sub(r'\{.*?\}|\[.*?\]','',z.split('|')[0])
        if key not in b or k<b[key][0]: b[key]=(k,sc,n,rep,dict(Counter(re.findall('[BCESYLO]',t))),z)
for v in sorted(b.values(),key=lambda x:x[0])[:int(sys.argv[1])]: print('false' if v[0][0] else 'true','missing',v[0][1],'score',v[1],'length',v[2],'repeats',v[3],v[4]); print('  ',v[5])
