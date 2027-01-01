import re,sys
sys.path.insert(0,'.'); sys.path.insert(0,'nov')
l=open('night/test-O14a.init').read(); h=l.split('|')[1].split()
from line import line,false_heads
from pick import lead,mm
ends=['18' if int(x.split()[1])>6 else '12' for x in open('h18/a4/p0.plan') if x.strip()]
t=open('/tmp/atw23/compositions.md').read().split('\n## 21.')[1].split('\n## ')[0]
H=[x.split('|')[3].strip() for x in t.splitlines() if re.match(r'\| [A-W] \|',x)]
own=lambda s:sum(mm[r] for r in lead(s)[:16])
print('different from Op. 14:',[(a,o,own(o),n,own(n)) for a,o,n in zip('ABCDEFGHIJKLMNOPQRSTUVW',H,h) if o!=n])
for n,S in (('Op14',H),('start',h)): print(n,sorted(own(x) for x in S),'under 22:',sum(own(x)<22 for x in S),'stiff',sum(line(*x)[2] for x in zip(S,ends)),'false',sum(false_heads(*x) for x in zip(S,ends)))
