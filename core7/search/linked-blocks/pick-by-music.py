"""Proves peals and shows the best by a music score in which 5678s and 8765s count far more than other runs, for each number of substitutions, against a reference peal."""
import os,sys; HERE=os.path.dirname(os.path.abspath(__file__)); TOP=os.path.dirname(os.path.dirname(HERE)); sys.path[:0]=[HERE,os.path.join(TOP,'tools')]
import sys,re; from view import study; from collections import Counter
N=int(sys.argv[1]); ref=sys.argv[2]; R=[]; seen=set(); bad=0
def val(d): return 2*d['back']+1.2*d['front']+.8*d['rev']+.25*d['runs']+.1*d['com']+.1*min(55,d['balance'])-.2*d['changed']-1.5*max(0,d['longest']-5)
def show(d,c,l): print({k:d[k] for k in('notes','changed','length','back','front','rev','runs','com','longest','balance')},'score %.1f'%val(d),dict(sorted(c.items(),key=lambda x:x[1]))); print('  ',d['subs']); print('  ',l)
for f in sys.argv[2:]:
    for l in open(f):
        l=l.strip()
        if l.count('|')!=3 or l in seen: continue
        seen.add(l); d=study(l)
        if d is None: bad+=1; continue
        c=Counter(re.findall('[BCESYLO]',l))
        if f==ref: print('reference'); show(d,c,l)
        R.append((d,c,l))
R.sort(key=lambda r:-val(r[0])); print(len(R),'proved',bad,'not; substitutions',dict(Counter(r[0]['notes'] for r in R)))
for n in sorted({r[0]['notes'] for r in R}):
    if n<=4:
        print('---',n,'substitutions'); 
        for r in [r for r in R if r[0]['notes']==n][:N]: show(*r)
