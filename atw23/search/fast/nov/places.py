# places.py: for every composition in the file, 78 places away from the half lead, and how much of each method is right place
import sys,re; sys.path.insert(0,'.')
from names import half,name
from collections import Counter
MD=open('/tmp/atw23/compositions.md').read(); ON={5:'Op. 6',12:'Op. 7',13:'Op. 8',16:'Op. 9',14:'Op. 10',18:'Op. 11',19:'Op. 12',20:'Op. 13',21:'Op. 14',26:'Op. 15',27:'Op. 16',28:'Op. 17',29:'Op. 18',31:'Op. 19'}
def sect(h): # R cross-place-cross, W place-cross-place, M anything else, for each time the treble dodges
    c=half(h); s=''
    for i in (0,4,8,12): t=''.join('x' if q=='-' else 'p' for q in c[i:i+3]); s+={'xpx':'R','pxp':'W'}.get(t,'M')
    return s
def at78(h): return [(i+1,p) for i,p in enumerate(half(h)[:15]) if p!='-' and '7' in p and '8' in p]
if __name__=='__main__':
    for s in re.split(r'^## (?=\d+\.)',MD,flags=re.M)[1:]:
        n=int(s.split('.')[0]); m=re.findall(r'^\| ([A-Z]) \|(.*)$',s,re.M); T=[]
        for a,r in m:
            h=[x.strip() for x in r.split('|') if re.fullmatch(r'[-\d.]+',x.strip()) and len(x.strip())>12]; assert len(h)==1 and len(half(h[0]))==16,(n,a,r); T.append((a,h[0],'18' if '| 18 |' in r else '12'))
        assert len(T)==23,(n,len(T)); bad=[(a,h,at78(h)) for a,h,_ in T if at78(h)]; odd={a:sum(half(h)[i]!='-' for i in range(0,16,2)) for a,h,_ in T}; S={a:sect(h) for a,h,_ in T}
        right=[a for a in S if odd[a]==0]; allw=[a for a in S if 'R' not in S[a] and set(S[a])=={'W'}]; k=Counter(4-S[a].count('R') for a in S)
        print('%2d %-7s right throughout %2d %-12s| sections not right place 1:%d 2:%d 3:%d 4:%d | wrong throughout %s | odd changes with places %d of 184 | quarters R/M/W %s | half-lead 78: %d | 78 elsewhere: %s'%(n,ON.get(n,''),len(right),''.join(right),k[1],k[2],k[3],k[4],''.join(allw) or '-',sum(odd.values()),[sum(S[a].count(c) for a in S) for c in 'RMW'],sum(half(h)[15]=='78' for _,h,_ in T),bad or 'none'))
    for t,h in (('Cambridge','-38-14-1258-36-14-58-16-78'),('Yorkshire','-38-14-58-16-12-38-14-78'),('London','38-38.14-12-38.14-14.58.16-16.58'),('Bristol','-58-14.58-58.36.14-14.58-14-18')): print(t,sect(h),at78(h),name(h),name(h,'18'))
