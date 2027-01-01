import sys; sys.path.insert(0,'.')
from names import *
def lines(f): return [l for l in open(f).read().split('\n') if '|' in l]
def sc(l):
    m=re.search(r's (\d+) \((\d+)/(\d+)',l); return int(m[1])*.1+int(m[2])+int(m[3])
if __name__=='__main__':
    for f in sys.argv[1:]:
        try: L=lines(f)
        except OSError: print(f,'none yet'); continue
        bad=0
        for l in L:
            c=Counter(re.sub('[^A-Za-z]','',n[0][0])[0].upper() for h in l.split('|')[1].split() for n in [name(h)] if n); bad+=any(v>1 for v in c.values())
        b=sorted(L,key=sc,reverse=True)[:3]; print(f,len(L),'sets; with two library methods sharing a first letter:',bad)
        for l in b: print('   %.1f'%sc(l),l.split('|')[0],[(chr(65+i),n[0][0]) for i,h in enumerate(l.split('|')[1].split()) for n in [name(h)] if n])
