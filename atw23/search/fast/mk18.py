# mk18.py DIR COUNT PER_START [LIST]: plan files for the best arrangements, each rung as a check
import sys; sys.path.insert(0,'.')
from plan18 import *
d,want,per=sys.argv[1],int(sys.argv[2]),int(sys.argv[3]); gs,calls,t=parse(open(d+'/line.txt').read().strip()); ms=methods(gs); n=Counter(); k=0
for l in open(d+'/'+(sys.argv[4] if len(sys.argv)>4 else 'open.txt')):
    f=l.split(); s=int(f[1]); od=[int(x.split(':')[1]) for x in f[2:]]
    if n[s]>=per: continue
    n[s]+=1; r=ring18(ms,od,calls,(ms[0][2][0],0)); assert (r['round'],r['leads'],r['ends'],r['work'],r['methods'])==(True,161,161,1127,23)
    open('%s/p%d.plan'%(d,k),'w').write(''.join('%s %d %s\n'%(chr(65+i),od[i],' '.join(LH[c,l] for l,c in enumerate(m))) for i,(_,_,m) in enumerate(ms))); open('%s/p%d.start'%(d,k),'w').write(str(s))
    open('%s/p%d.txt'%(d,k),'w').write(''.join(chr(65+i)+'abcdefghjklm'[o-1] for i,o in enumerate(od))+' '+''.join(chr(65+i)+c for i,c in r['seq'])+'\n')
    print('p%d'%k,f[0],'start',s,'groups',''.join(sorted('abcdefghjklm'[o-1] for o in od)),'8ths place',[chr(65+i) for i,o in enumerate(od) if o>6],'bobs',r['bobs'],'singles',r['singles'],'changes',r['changes']); k+=1
    if k>=want: break
