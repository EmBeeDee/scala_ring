# save18.py PLANTXT OUT SECTION TITLE NOTE: proves the best set and puts it in the saved compositions, replacing the section of that number
import sys; sys.path.insert(0,'.')
from show18 import *
plan=open(sys.argv[1]).read().strip(); l=max(lines(sys.argv[2]),key=sc); hs=l.split('|')[1].strip(); b,n=best(plan,hs); s,v=write('T','N',b[3],hs); k=sys.argv[3]
s=s.replace('## T\n\nN\n','## %s. %s: %d method music, %d/%d\n\n%s\n'%(k,sys.argv[4],v['method'],v['total'],v['r56'],sys.argv[5]),1); p='/tmp/atw23/compositions.md'; t=open(p).read(); parts=re.split(r'(?m)^(?=## )',t); parts=[x for x in parts if not x.startswith('## %s.'%k)]; open(p,'w').write(''.join(x.rstrip('\n')+'\n\n' for x in parts)+s.rstrip('\n')+'\n'); print(v); open('chk-line.txt','w').write(plan+'|'+hs+'\n')
