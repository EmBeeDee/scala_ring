"""Shows, for each peal, how many leads of each method lie in the parts rung alike and in the substitutions, and how many courses the plain block has."""
import os,sys; HERE=os.path.dirname(os.path.abspath(__file__)); TOP=os.path.dirname(os.path.dirname(HERE)); sys.path[:0]=[HERE,os.path.join(TOP,'tools')]
import sys,re,collections
for f in sys.argv[1:]:
    l=[x for x in open(f) if x.count('|')==3][0]; ps=[re.findall(r"[A-Z]+[-']",re.sub(r'\s','',p)) for p in l.split('|')[:3]]
    same=collections.Counter(); rest=collections.Counter()
    for a in zip(*ps):
        b=[re.sub("[-']",'',x) for x in a]
        for x in b: (same if len(set(b))==1 else rest).update(x)
    print(f.split('/')[-1],'alike',dict(sorted(same.items())),'| changed courses',dict(sorted(rest.items())),'| alike a part',sum(same.values())//3)
