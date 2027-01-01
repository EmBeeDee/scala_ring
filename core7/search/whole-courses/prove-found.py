"""Turns every block the complete search finds into peals and proves them. Where a course is to be put in, every lead end is tried, entering and leaving plain or by any call, whatever the search itself said about joining. Arguments: .found file, work needed (343 for all seven methods). Peals go to FILE.peals, one a line, ready for indep.py and spin.py."""
import os,sys; HERE=os.path.dirname(os.path.abspath(__file__)); TOP=os.path.dirname(os.path.dirname(HERE)); sys.path[:0]=[HERE,os.path.join(TOP,'tools')]
import sys,re; from prover import prove,nxt,leadrows,R
T=lambda s:re.findall(r"[A-Z][-']?",s); need=int(sys.argv[2]) if len(sys.argv)>2 else 343; out=open(sys.argv[1]+'.peals','w'); n=bad=blocks=joined=0; seen=set(); LR={}
def rows(h,m):
    if (h,m) not in LR: LR[h,m]=frozenset(leadrows(h,m))
    return LR[h,m]
def file(tag,s):
    global n,bad
    e,c,rep,atw,_,_=prove(s,1); n+=1; good=e==R and rep==0 and len(atw)>=need; bad+=not good
    if good: out.write(f'{tag} {c} : {s}\n')
    else: print('NOT A PEAL',e==R,c,rep,len(atw),s[:200])
for l in open(sys.argv[1]):
    f=l.split(); M=re.fullmatch(r'[A-Z]*-[A-Z-]*?-([A-Z-])-\d+',f[0])[1]; b=T(f[3]); assert len(b)==int(f[2]); body=''.join(b)
    if body in seen: continue
    seen.add(body); blocks+=1
    if M=='-': file(f[0],body*3); continue
    e,c,rep,_,ld,all_=prove(body*3,1); assert e==R and rep==0; ways=0
    for i,(h,m,call) in enumerate(ld[:len(b)]):
        z=nxt(h,m,call)
        for a in (None,'-',"'"):
            if a==call: continue
            g=k=nxt(h,m,a); u=set()
            for _ in range(7): u|=rows(k,M); last=k; k=nxt(k,M,None)
            if len(u)<224 or u&all_: continue
            for d in (None,'-',"'"):
                if nxt(last,M,d)==z: ways+=1; file(f[0],''.join(b[:i]+[m+(a or '')]+[M]*6+[M+(d or '')]+b[i+1:])+body*2)
    joined+=ways>0
print(blocks,'blocks;',joined,'take the course;',n,'peals written out,',bad,'failed the proof')
