import os,sys; HERE=os.path.dirname(os.path.abspath(__file__)); TOP=os.path.dirname(os.path.dirname(HERE)); sys.path[:0]=[HERE,os.path.join(TOP,'tools')]
import sys,pickle; exec(open(os.path.join(HERE,'rate_starts.py')).read().split('o=[]')[0])
W=5; w=int(sys.argv[1]); keep=[]; n=bad=st=0
def trim(keep):
    g={}
    for x in sorted(keep,key=lambda x:-x[0][0]): g.setdefault((x[2],x[0][7]),[]).append(x)
    return [x for v in g.values() for x in v[:300]]
for k,l in enumerate(open('fin/all.txt')):
    if k%W!=w or ' : ' not in l: continue
    how,z=l.strip().split(' : '); t=re.sub(r"[^BCESYLO'-]",'',z); q=[(a,b or None) for a,b in re.findall(r"([A-Z])([-']?)",t)]; n+=1; two='one more' not in how and 'put in' not in how
    r=rate(q)
    if r[8] or r[9]: bad+=1; continue
    keep.append((r,0,how,z))
    if two and r[7]>=5100:
        h=R
        for i in range(len(q)):
            if i and h[6:] in('78','87') and q[i-1][1]: keep.append((rate(q[i:]+q[:i]),i,how,z)); st+=1
            h=nx(h,*q[i])
    if len(keep)>60000: keep=trim(keep)
pickle.dump(trim(keep),open(f'fin/k{w}','wb')); print(n,'peals',bad,'bad',st,'other starts',flush=True)
