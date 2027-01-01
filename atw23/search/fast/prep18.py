# prep18.py LIST N DIR: the Nth plan of LIST becomes DIR/table.in, any.plan and line.txt
import sys; sys.path.insert(0,'.')
from plan18 import *
lst,n,d=sys.argv[1],int(sys.argv[2]),sys.argv[3]; os.makedirs(d,exist_ok=True); line=open(lst).read().splitlines()[n]; open(d+'/line.txt','w').write(line+'\n'); gs,calls,t=parse(line); ms=methods(gs)
rng=random.Random(1); arr=[rng.choice(list(cycles(i))) for _,i,_ in gs]; od=order(gs,arr); assert ring18(ms,od,calls,(ms[0][2][0],0))['round']
hs=lambda m:' '.join(LH[c,l] for l,c in enumerate(m))
open(d+'/any.plan','w').write(''.join('%s %d %s\n'%(chr(65+i),od[i],hs(m)) for i,(_,_,m) in enumerate(ms)))
open(d+'/table.in','w').write(''.join('%d %d %s\n'%(n,g,hs(m)) for n,_,m in ms for g in range(1,13)))
