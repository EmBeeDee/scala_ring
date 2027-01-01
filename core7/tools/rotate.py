"""For each peal given, one per line with | at the part ends: every starting lead with 7 and 8 at home, so that the tenors stay together, which gives part ends 34256 and 42356, with the music from there and which parts then differ."""
import sys,re
from score import *
def leads(t): return [re.findall(r"[A-Z][-']?",bare(p)) for p in t.split('|') if p.strip()]
def shape(tk,k):
    n=len(tk[0]); a,b,c=tk; q=[a[k:]+b[:k],b[k:]+c[:k],c[k:]+a[:k]]; same=lambda x,y:x==y
    return q,('1=2' if q[0]==q[1] else '2=3' if q[1]==q[2] else '1=3' if q[0]==q[2] else 'all differ')
if __name__=='__main__':
    out=[]
    for f in sys.argv[1:]:
        for line in open(f):
            if line.count('|')!=3: continue
            tk=leads(line); home=[x[0] for x in prove(''.join(''.join(x) for x in tk),1)[4]]
            for k in range(1,len(tk[0])):
                if not home[k].endswith('78'): continue
                q,s=shape(tk,k); e,l,fs,at,ld,rows=prove(''.join(''.join(x) for x in q),1); j=len(q[0]); pe=[ld[j][0][1:6],ld[j+len(q[1])][0][1:6]]
                if set(pe)!={'34256','42356'}: continue
                m=[sum(x) for x in zip(*(music(r) for r in rows))]; ms=[x[1] for x in ld]; c=Counter(ms)
                d=[sum(x!=y for x,y in zip(q[0],q[i])) if len(q[0])==len(q[i]) else -1 for i in (1,2)]
                out.append((m[0],dict(k=k,ends=pe,round=e==R,length=l,repeats=fs,atw=len(at),runs=m[0],r56=m[1],s65=m[2],same=s,differ=d,balance=100*min(c.values())//max(c.values()),com=sum(ms[i]!=ms[i-1] for i in range(1,len(ms)))),' |\n     '.join(''.join(x).replace('-','- ').replace("'","' ") for x in q)))
    out.sort(key=lambda x:-x[0]); print(len(out),'starts'); from collections import Counter as C; print(C((o[1]['same'],o[1]['k']) for o in out))
    for o in out[:4]: print(o[1]); print('    ',o[2])
