#!/bin/zsh
# table18.sh DIR THREADS: music table for the usable lead head groups only, spread back to twelve rows a method
cd /tmp/atw23/search/fast; d=$1
python3 -I - $d split <<'P'
import sys; sys.path.insert(0,'.'); d=sys.argv[1]
from plan18 import *
gs,calls,t=parse(open(d+'/line.txt').read().strip()); ms=methods(gs); T=open(d+'/table.in').read().splitlines(); keep=[]
for p,(n,j,_) in enumerate(ms):
    for k in gs[n][1]:
        if k!=j: keep.append(p*12+(j-k)%7+(6 if k in gs[n][2] else 0)-1)
open(d+'/keep.txt','w').write('\n'.join(map(str,keep))); open(d+'/part.in','w').write('\n'.join(T[k] for k in keep)+'\n'); print(len(keep),'rows')
P
./atw6 plan=$d/any.plan table=$d/part.in out=$d/part.out threads=$2 | tail -1
python3 -I - $d <<'P'
import sys; d=sys.argv[1]; k=[int(x) for x in open(d+'/keep.txt')]; o=open(d+'/part.out').read().splitlines(); n=len(open(d+'/table.in').read().splitlines()); z=['0'+' 0'*(len(o[0].split())-1)]*n
for a,b in zip(k,o): z[a]=b
open(d+'/table.out','w').write('\n'.join(z)+'\n')
P
