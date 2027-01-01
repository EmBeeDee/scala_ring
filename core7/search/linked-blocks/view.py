"""Proves the peals given and lists them best first: footnotes (a course which differs in all three parts counts as one), leads changed, music and variety."""
import os,sys; HERE=os.path.dirname(os.path.abspath(__file__)); TOP=os.path.dirname(os.path.dirname(HERE)); sys.path[:0]=[HERE,os.path.join(TOP,'tools')]
import sys,re,itertools
from prover import prove,R; from score import RUNS
from collections import Counter
def study(l):
    ps=[re.sub(r'\s','',p) for p in l.split('|')[:3]]; e,ln,rep,atw,ld,rows=prove(''.join(ps),1)
    if e!=R or rep or len(atw)!=343: return None
    s=[re.findall(r"[A-Z]+[-']",p) for p in ps]; notes=[];
    for i,a in enumerate(zip(*s)):
        b=[re.sub(r"[-']",'',x) for x in a]
        if len(set(b))==1: continue
        if len(set(b))==3: notes.append((i,'all',b,sum(len(x) for x in b)-len(b[0]))); continue
        m=max(b,key=b.count); p=[k for k in range(3) if b[k]!=m][0]; o=b[p]; x=0
        while x<min(len(m),len(o)) and m[x]==o[x]: x+=1
        y=0
        while y<min(len(m),len(o))-x and m[-1-y]==o[-1-y]: y+=1
        k=max(len(m),len(o)); new=(i,p+1,(m[x:len(m)-y],o[x:len(o)-y]),k-x-y,k-x,k-y)
        # two short changes side by side in one part, no more than five leads from end to end, count as one across the call
        if notes and notes[-1][0]==i-1 and notes[-1][1]==p+1 and len(notes[-1])==6 and notes[-1][4]+new[5]<=5: w=notes.pop(); notes.append((i,p+1,(w[2][0]+'|'+new[2][0],w[2][1]+'|'+new[2][1]),w[3]+new[3]))
        else: notes.append(new)
    ms=[x[1] for x in ld]; n=lambda t,w:sum(r[w:w+4]==t for r in rows); c=Counter(ms)
    d=dict(notes=len(notes),sections=sum(len(set(re.sub(r"[-']",'',x) for x in a))>1 for a in zip(*s)),changed=sum(x[3] for x in notes),length=ln,back=n('5678',4),front=n('5678',0),rev=n('8765',4)+n('8765',0),runs=sum((r[:4] in RUNS)+(r[4:] in RUNS) for r in rows),s65=n('6578',4)+n('6578',0),com=sum(ms[i]!=ms[i-1] for i in range(1,len(ms))),longest=max(len(x.group()) for x in re.finditer(r'(.)\1*',''.join(ms))),balance=100*min(c.values())//max(c.values()),calls=sum(1 for x in ld if x[2]))
    d['worth']=d['back']+.7*d['front']+.35*d['rev']+.12*d['runs']+.1*d['com']+.1*min(60,d['balance'])-.25*d['changed']-1.5*max(0,d['longest']-4); d['subs']=' ; '.join(f"part {p}: {'/'.join(b)}" for _,p,b,*_ in notes); return d
if __name__=='__main__':
    out=[]; bad=0; seen=set()
    for f in sys.argv[2:]:
        for l in open(f):
            if l.count('|')!=3 or l.strip() in seen: continue
            seen.add(l.strip()); d=study(l)
            if d is None: bad+=1
            else: out.append((d,l.rstrip()))
    out.sort(key=lambda x:-x[0]['worth']); print(len(out),'proved,',bad,'not')
    for d,l in out[:int(sys.argv[1])]: print(' '.join(f'{k} {v:.1f}' if isinstance(v,float) else f'{k} {v}' for k,v in d.items())); print('  '+l.strip())
