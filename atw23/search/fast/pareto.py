# pareto.py OUT...: the sets which no other set beats on method music, peal music and 5678 rows together
import sys,re
s={}
for f in sys.argv[1:]:
    for l in open(f):
        m=re.match(r'(\S+)s (\d+) \((\d+)/(\d+)\) start (\d+) delight (\d+) named (\d+) \|(.*)',l)
        if m: s[m[8].strip()]=(int(m[2]),int(m[3]),int(m[4]),int(m[6]),int(m[7]),m[1],f)
v=sorted(s.items(),key=lambda x:-(x[1][0]/10+x[1][1]+x[1][2]))
def beaten(a): return any(b!=a and all(q>=p for p,q in zip(a[:3],b[:3])) and b[:3]!=a[:3] for _,b in v)
n=0
for h,a in v:
    if not beaten(a):
        print('%.1f  %d (%d/%d) delight %d named %d at %ss %s'%(a[0]/10+a[1]+a[2],*a)); n+=1
        if n==25: break
