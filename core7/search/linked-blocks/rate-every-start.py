"""Rates peals from every start with the tenors together: rk.py worker workers out files.."""
import os,sys; HERE=os.path.dirname(os.path.abspath(__file__)); TOP=os.path.dirname(os.path.dirname(HERE)); sys.path[:0]=[HERE,os.path.join(TOP,'tools')]
import sys,pickle; a=sys.argv[1:]; exec(open(os.path.join(HERE,'rate_starts.py')).read().split('o=[]')[0]); w,W=int(a[0]),int(a[1]); o=[]; n=0; seen=set(); L=[]
for f in a[3:]:
    for l in open(f):
        z=l.rstrip().split(' : ')[-1]; z=z.split(' ',2)[2] if z.startswith('PEAL') else z
        if '|' in z and z not in seen: seen.add(z); L.append(z)
def toks(z): return [(x,y or None) for x,y in re.findall(r"([A-Z])([-']?)",re.sub(r"[^BCESYLO'-]",'',z))]
base=[]
for z in L[w::W]: r=rate(toks(z)); assert r[8]==r[9]==0,(r,z); base.append((r,0,z))
base.sort(key=lambda x:-x[0][0]); o=[]
for r0,_,z in base[:1500]:
    q=toks(z); h=R
    for i in range(len(q)):
        if h[6:] in('78','87') and (i==0 or q[i-1][1]): o.append((rate(q[i:]+q[:i]),i,z))
        h=nx(h,*q[i])
o.sort(key=lambda x:-x[0][0]); pickle.dump((len(base),o[:400]),open(f'{a[2]}.{w}','wb'))
