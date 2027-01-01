# mk23.py: a plan file and starting course for each version in versions.json, the mixed lead head groups first; versions.txt lists them
import json
v=json.load(open('v23/versions.json')); v.sort(key=lambda z:(len(set(z[0][2]))==1,-z[0][3])); out=open('v23/versions.txt','w')
for n,z in enumerate(v):
    d,q,g,mus,s=z[0]; rot=list(map(int,open(d+'/rots.txt').read().splitlines()[q].split()))
    ways={o:[l.split()[2:] for l in open('%s/t%s.in'%(d,o))] for o in set(g)}
    open('v23/v%03d.plan'%n,'w').write(''.join('%s %s %s\n'%(chr(65+i),o,' '.join(ways[o][w])) for i,(w,o) in enumerate(zip(rot,g)))); open('v23/v%03d.start'%n,'w').write(str(s))
    print('v%03d'%n,d,q,g,mus,s,file=out)
print(len(v),'plans')
