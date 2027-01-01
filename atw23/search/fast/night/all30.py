# all30.py OUT N: every all-Delight set found on v003, the best N by music, method music, stiffness, falseness and repeated second sections together, written to OUT
import re,glob,sys
sys.path[:0]=['.','nov']
from collections import Counter
from variety import secs
S={}
for f in glob.glob('v23/D[LMS]*-v003-*.out'):
    for l in open(f):
        m=re.match(r'\s*[\d.]+s\s+(\d+)\s+\((\d+)/(\d+)\).*?delight (\d+).*?stiff ([\d.]+) false (\d+)',l)
        if m and m[4]=='23' and l.endswith('\n'):
            h=l.split('|')[1].split(); c=Counter(secs(x)[1] for x in h); top=max(c.values())
            S[' '.join(h)]=(int(m[3]),int(m[2]),int(m[1]),float(m[5]),int(m[6]),top,sum(max(0,x-5) for x in c.values()),l)
v=lambda s,w:.2*s[2]+.45*s[1]+.85*s[0]-w*s[3]-.1*s[4]-3*s[6]
k=set()
for w in (.3,.8): k|=set(sorted(S,key=lambda h:-v(S[h],w))[:int(sys.argv[2])])
open(sys.argv[1],'w').writelines(S[h][-1] for h in k); print(len(S),'sets',len(k),'kept')
n=' '.join(open('nov/new30.line').read().split('|')[1].split()); print('comp 30',S[n][:-1],round(v(S[n],.3),1),round(v(S[n],.8),1))
for h in sorted(k,key=lambda h:-v(S[h],.55))[:10]: print(S[h][:-1],round(v(S[h],.3),1),round(v(S[h],.8),1))
