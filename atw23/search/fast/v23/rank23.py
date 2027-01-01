# rank23.py SEED...: the best plain music count each version reached in the trials with these seeds, and when its first true peal came
import sys,re,os
info={l.split()[0]:l.split() for l in open('v23/versions.txt')}; R=[]
for v in info:
    b=[]; first=[]
    for s in sys.argv[1:]:
        f='v23/T%s-%s.out'%(s,v)
        if not os.path.exists(f.replace('.out','.log')): continue
        p=[tuple(map(int,re.match(r'(\d+)s (\d+) \((\d+)/',l).groups())) for l in open(f)] if os.path.exists(f) else []
        b.append(max([x[2] for x in p] or [0])); first.append(p[0][0] if p else None)
    if b: R.append((max(b),b,first,v,info[v]))
R.sort(key=lambda z:-z[0]); print(len(R),'tried,',sum(r[0]>0 for r in R),'gave a true peal')
for r in R[:30]: print(r[3],r[1],'first at',r[2],r[4][1],'rotation',r[4][2],r[4][3],'room',r[4][4])
