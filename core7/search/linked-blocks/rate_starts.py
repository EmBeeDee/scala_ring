import os,sys; HERE=os.path.dirname(os.path.abspath(__file__)); TOP=os.path.dirname(os.path.dirname(HERE)); sys.path[:0]=[HERE,os.path.join(TOP,'tools')]
import sys,pickle; from tune_two_substitutions import *
def rate(q):
    h=R; L=[]
    for m,c in q: L.append(lead(h,m)); h=nx(h,m,c)
    assert h==R; ms=[m for m,_ in q]; cnt=Counter(ms); com=sum(a!=b for a,b in zip(ms,ms[1:])); b,f,r,u=(sum(x[i] for x in L) for i in (2,3,4,5)); lo=min(cnt.values()); w=0
    for x in L: w|=x[1]
    v=2*b+1.2*f+.8*r+.25*u+.1*com+.1*min(55,100*lo/max(cnt.values()))+1.5*min(15,lo)
    return v,b,f,r,u,com,dict(sorted(cnt.items(),key=lambda x:x[1])),32*len(L),32*len(L)-len(set().union(*(x[0] for x in L))),343-bin(w).count('1')
o=[]
for l in open(sys.argv[1]):
    z=l.split(' : ')[-1].strip(); S=parse(z); q=seq(S)
    for i in range(len(q)):
        if i==0 or q[i-1][1]:
            r=rate(q[i:]+q[:i]); assert r[8]==r[9]==0; o.append((r,i,z))
o.sort(key=lambda x:-x[0][0]); pickle.dump(o[:400],open(sys.argv[1]+'.sp','wb')); print(len(o),'starts')
