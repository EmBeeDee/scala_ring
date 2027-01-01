import os,sys; HERE=os.path.dirname(os.path.abspath(__file__)); TOP=os.path.dirname(os.path.dirname(HERE)); sys.path[:0]=[HERE,os.path.join(TOP,'tools')]
import sys,pickle; exec(open(os.path.join(HERE,'rate_starts.py')).read().split('o=[]')[0]); w=int(sys.argv[1]); o=[]; n=0
K=[x for v in range(5) for x in pickle.load(open(f'fin/k{v}','rb')) if ('one more' in x[2] or 'put in' in x[2])]; K.sort(key=lambda x:-x[0][0]); g={}
for x in K: g.setdefault((x[2],x[0][7]),[]).append(x)
K=[x for v in g.values() for x in v[:250]]
for x in K[w::5]:
    q=[(a,b or None) for a,b in re.findall(r"([A-Z])([-']?)",re.sub(r"[^BCESYLO'-]",'',x[3]))]; h=R
    for i in range(len(q)):
        if h[6:] in('78','87') and (i==0 or q[i-1][1]): r=rate(q[i:]+q[:i]); assert r[8]==r[9]==0; o.append((r,i,x[2],x[3])); n+=1
        h=nx(h,*q[i])
pickle.dump(sorted(o,key=lambda x:-x[0][0])[:500],open(f'fin/s{w}','wb')); print(len(K[w::5]),'peals',n,'starts')
