"""For each peal given, one per line with | at the part ends: proves it, and reports the part ends, which leads differ between the parts, and the music as it starts."""
import sys,re
from score import *
def report(t):
    ps=[bare(p) for p in t.split('|') if p.strip()]; e,l,f,a,ld,rows=prove(''.join(ps),1); tk=[re.findall(r"[A-Z][-']?",p) for p in ps]; ends=[]; k=0
    for p in tk: k+=len(p); ends.append((ld[k][0] if k<len(ld) else e)[1:6])
    m=[sum(x) for x in zip(*(music(r) for r in rows))]; ms=[x[1] for x in ld]; n=len(ms); c=Counter(ms); same=[len(x) for x in tk]
    out=dict(round=e==R,length=l,repeats=f,atw=len(a),com=sum(ms[i]!=ms[i-1] for i in range(1,n)),longest=max(len(x.group()) for x in re.finditer(r'(.)\1*',''.join(ms))),balance=100*min(c.values())//max(c.values()),ends=ends,runs=m[0],r56=m[1],s65=m[2],queens=m[3],bobs=sum(x[2]=='-' for x in ld),singles=sum(x[2]=="'" for x in ld),counts=''.join(f'{k}{c[k]} ' for k in sorted(c)).strip())
    if len(set(same))==1:
        calls=[[x[1:] for x in p] for p in tk]; out['samecalls']=calls[0]==calls[1]==calls[2]
        d={}
        for i in range(same[0]):
            v=[p[i][0] for p in tk]
            if len(set(v))>1: d[i+1]=''.join(v)
        out['oddpart']={('all' if len(set(v))==3 else '1' if v[1]==v[2] else '2' if v[0]==v[2] else '3') for v in d.values()}; out['varied']=len(d)
    return out
if __name__=='__main__':
    for f in sys.argv[1:]:
        for line in open(f):
            if line.count('|')==3 and line.startswith('  ') and 'UNLINKED' not in line: print(report(line.strip())); print('  ',line.strip())
