# mkrot.py DIR LIST PREFIX: plan files for the chosen lines of DIR/open.txt, with the calling which gives most changes of method, each rung as a check
import sys,time; sys.path.insert(0,'.')
from calling import *
d,lst,pre=sys.argv[1],sys.argv[2],sys.argv[3]; T=[l.split() for l in open(d+'/t1.in')]; W=[tuple(WHERE[h][0] for h in t[2:]) for t in T]
for k,l in enumerate(open(lst)):
    f=l.split(); t=[W[int(x.split(':')[0])] for x in f[2:]]; od=[int(x.split(':')[1]) for x in f[2:]]; b,n=bestcall(t,od,2); r=b[2]; assert (r['round'],r['leads'],r['both'],r['work'],r['methods'])==(True,161,322,1127,23)
    p='%s%d'%(pre,k); open(p+'.plan','w').write(''.join('%s %d %s\n'%(chr(65+i),od[i],' '.join(LH[c,q] for q,c in enumerate(m))) for i,m in enumerate(t))); open(p+'.start','w').write(f[1])
    open(p+'.txt','w').write(''.join(chr(65+i)+'abcdef'[o-1] for i,o in enumerate(od))+' '+''.join(chr(65+i)+c for i,c in r['seq'])+'\n')
    print(p,f[0],'start',f[1],'groups',''.join(sorted('abcdef'[o-1] for o in od)),'bobs',r['bobs'],'singles',r['singles'],'changes, longest run',b[0],'from',n,'callings',flush=True)
