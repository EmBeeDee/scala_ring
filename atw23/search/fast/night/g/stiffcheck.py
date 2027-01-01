# compare the search's own stiffness and falseness with the Python measure for every set written
import re,sys; sys.path[:0]=['nov','.']
from line import line,false_heads
for folder,plan,fs in (('h18','g9y/p6',['G24a','G24b']),('v23','v024',['G23a','G23b'])):
    ends=['18' if int(l.split()[1])>6 else '12' for l in open('%s/%s.plan'%(folder,plan)) if l.strip()]
    for f in fs:
        n=bad=0; ex=[]
        for l in open('%s/%s.out'%(folder,f)):
            m=re.search(r'stiff ([\d.]+) false (\d+) \|(.*)',l); h=m[3].split(); s=sum(line(x,e)[2] for x,e in zip(h,ends)); F=sum(false_heads(x,e) for x,e in zip(h,ends)); n+=1
            if abs(s-float(m[1]))>.01 or F!=int(m[2]): bad+=1; ex.append((m[1],s,m[2],F))
        print(f,n,'sets, disagree',bad,ex[:3])
print(ends)
