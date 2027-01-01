import re,glob
rows=[]
for f in glob.glob('v23/F[123]-*.out'):
    for l in open(f):
        m=re.match(r'\s*([\d.]+)s?\s+(\d+)\s+\((\d+)/(\d+)\)(.*?)\|',l)
        if m:
            s=re.search(r'stiff ([\d.]+) false (\d+)',m[5])
            rows.append((int(m[4]),int(m[3]),int(m[2]),float(s[1]) if s else -1,int(s[2]) if s else -1,f[4:-4],m[1]))
print(len(rows),'sets')
mid=lambda r:0.2*r[2]+0.45*r[1]+0.85*r[0]-0.3*r[3]-0.1*r[4]
def show(t,rs,k,n):
    print(t)
    for r in sorted(rs,key=k,reverse=True)[:n]: print(r,round(mid(r),1))
show('F3 by yardstick',[r for r in rows if r[5].startswith('F3')],mid,6)
show('all by yardstick',rows,mid,5)
show('all by key',rows,lambda r:r[:3],8)
