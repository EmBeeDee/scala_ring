import os,sys; HERE=os.path.dirname(os.path.abspath(__file__)); TOP=os.path.dirname(os.path.dirname(HERE)); sys.path[:0]=[HERE,os.path.join(TOP,'tools')]
import sys,pickle; exec(open(os.path.join(HERE,'rate_starts.py')).read().split('o=[]')[0]); o=[]; n=0
for l in open(sys.argv[1]):
    z=l.split(' : ')[-1].strip(); q=seq(parse(z)); h=R
    for i in range(len(q)):
        if h[6:] in('78','87') and (i==0 or q[i-1][1]):
            r=rate(q[i:]+q[:i]); assert r[8]==r[9]==0; n+=1; o.append((r,i,z,h))
        h=nx(h,*q[i])
o.sort(key=lambda x:-x[0][0]); pickle.dump(o[:300],open(sys.argv[1]+'.s2','wb')); print(n,'starts')
