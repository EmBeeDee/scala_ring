# txt23.py VERSION...: the calling which gives most changes of method for a version of the 23-method plans, written as its .txt file for choose.py and prove.sh
import sys; sys.path.insert(0,'.')
from calling import *
for v in sys.argv[1:]:
    P=[l.split() for l in open('v23/%s.plan'%v)]; od=[int(p[1]) for p in P]; t=[tuple(WHERE[h][0] for h in p[2:]) for p in P]
    b,n=bestcall(t,od,8); r=b[2]; assert (r['round'],r['leads'],r['both'],r['work'],r['methods'])==(True,161,322,1127,23)
    open('v23/%s.txt'%v,'w').write(''.join(chr(65+i)+'abcdef'[o-1] for i,o in enumerate(od))+' '+''.join(chr(65+i)+c for i,c in r['seq'])+'\n')
    print(v,'bobs',r['bobs'],'singles',r['singles'],'changes, longest run',b[0],'from',n,'callings')
