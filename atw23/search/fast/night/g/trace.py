import pickle,re,sys; sys.path[:0]=['nov','.']
from line import line,false_heads
l=open('night/g/a0.out').read(); h=l.split('|')[1].split(); print(l.split('|')[0])
ends=['18' if int(x.split()[1])>6 else '12' for x in open('h18/g9y/p6.plan') if x.strip()]
plan=open('night/g/g24.txt').read().split(' ')[0]; names=sorted(re.findall(r'(.).',plan)); print(plan); print('plan ends',[(n,e) for n,e in zip(names,ends) if e!='12'])
o=[o for o in pickle.load(open('night/g/choose-g24.pkl','rb')) if o[-1].split()==h]; print('ranked',o[0][13],o[0][15])
s=[(n,x,e,line(x,e)) for n,x,e in zip(names,h,ends)]; print('sum',sum(z[3][2] for z in s))
for n,x,e,v in s:
    a=line(x,'12')[2]; b=line(x,'18')[2]
    if v[2] or a!=b: print(n,x,e,v,'with 12',a,'with 18',b)
