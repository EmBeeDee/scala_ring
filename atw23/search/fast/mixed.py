# mixed.py CALLS MAXLEN OUT: every closed set of calls at one place in the course, pure or mixed, as course numbers and calls
import sys; sys.path.insert(0,'.')
from build import *
PNS={'-':'14','s':'1234','x':'16','y':'1256'}
def cycles(kinds,longest):
    out=[]
    for l in range(7):
        su={k:{c:called(c,l,PNS[k]) for c in ALL} for k in kinds}
        for c0 in ALL:
            def go(path,calls):
                for k in kinds:
                    d=su[k][path[-1]]
                    if d is None: continue
                    if d==c0 and len(path)>1: out.append((l,tuple(path),calls+k))
                    elif d>c0 and d not in path and len(path)<longest: go(path+[d],calls+k)
            go([c0],'')
    return out
if __name__=='__main__':
    ORD=[l.split()[0] for l in open('cmusic.txt')]; ix={c:i for i,c in enumerate(ORD)}; C=cycles(sys.argv[1],int(sys.argv[2])); w=Counter()
    with open(sys.argv[3],'w') as f:
        for l,p,k in C: f.write('%d %d %s %s\n'%(l,len(p),' '.join(str(ix[c]) for c in p),k)); w[min(k[i:]+k[:i] for i in range(len(k)))]+=1
    print(sys.argv[1],len(C),'sets of calls; positions',sorted({l for l,_,_ in C}),dict(w) if len(w)<30 else Counter(len(k) for k in w.elements()))
