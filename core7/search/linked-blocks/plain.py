"""The plain block of each peal, taking the commonest of the three parts in each section (the first where all differ)."""
import os,sys; HERE=os.path.dirname(os.path.abspath(__file__)); TOP=os.path.dirname(os.path.dirname(HERE)); sys.path[:0]=[HERE,os.path.join(TOP,'tools')]
import sys,re
out=set()
for f in sys.argv[1:]:
    for l in open(f):
        if l.count('|')!=3: continue
        ps=[re.findall(r"[A-Z]+[-']",re.sub(r'\s','',p)) for p in l.split('|')[:3]]
        if len({len(p) for p in ps})==1: out.add(''.join(max(a,key=a.count) for a in zip(*ps)))
print('\n'.join(sorted(out)))
