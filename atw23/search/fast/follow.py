import sys,re
g,l=open(sys.argv[1]).read().split(); grp=dict(re.findall(r'(.)(.)',g)); L=re.findall(r'([A-Z])([-s]?)',l); print(''.join(sorted({L[(i+1)%161][0] for i in range(161) if grp[L[i][0]]>'f'})))
