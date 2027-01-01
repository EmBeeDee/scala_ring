# mktab.py DIR: every way for a method with all twelve kinds of lead end, for the opening check
import sys
d=sys.argv[1]; L=open(d+'/t1.in').read().splitlines(); open(d+'/table.in','w').write(''.join('%s %d %s\n'%(l.split(' ',2)[0],g,l.split(' ',2)[2]) for l in L for g in range(1,13)))
