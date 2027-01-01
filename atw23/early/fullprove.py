# Independent proof of a composition on a whole-course plan: python3 -I fullprove.py planfile lineno logfile ['filter']
import sys,re
from collections import Counter,defaultdict
R='12345678'
def ap(row,pl):
    r=list(row); i=1
    while i<=8:
        if i in pl: i+=1
        else: r[i-1],r[i]=r[i],r[i-1]; i+=2
    return ''.join(r)
def pns(s): return [set() if t in '-x' else {int(c) for c in t} for t in re.findall(r'-|x|\d+',s)]
LHN={'13527486':'a','15738264':'b','17856342':'c','18674523':'d','16482735':'e','14263857':'f'}
plan=open(sys.argv[1]).read().split('\n')[int(sys.argv[2])]; f=plan.split('|'); ms=f[1].split(); tour=re.findall(r'([A-W])([-s]?)',f[2])
sols=[l for l in open(sys.argv[3]) if 'SOLUTION' in l and (len(sys.argv)<5 or sys.argv[4] in l)]
runs={'1234','2345','3456','4567','5678','8765','7654','6543','5432','4321'}
def prove(sol,show=False):
    half={int(a):pns(b.split(',')[0]) for a,b in re.findall(r'C(\d+)\.0/(\S+) \(-?\d+\)',sol)}; txt={int(a):b.split(',')[0] for a,b in re.findall(r'C(\d+)\.0/(\S+) \(-?\d+\)',sol)}
    assert len(half)==23
    lead={}
    for i,h in half.items():
        assert len(h)==16,(i,len(h)); full=h+h[:15][::-1]; x=R; tr=[]
        for c in full: x=ap(x,c); tr.append(x.index('1')+1)
        assert LHN[ap(x,{1,2})]==ms[i][0],'lead head group'; assert tr[:16]==[2,1,2,3,4,3,4,5,6,5,6,7,8,7,8,8],'treble path'; lead[i]=full
    def ring(t):
        x=R; rows=[]; atw=defaultdict(set); heads=[]
        for m,c in t:
            i=ord(m)-65; heads.append(x)
            for b in '2345678': atw[i].add((b,x.index(b)))
            for ch in lead[i]+[{'':{1,2},'-':{1,4},'s':{1,2,3,4}}[c]]: rows.append(x); x=ap(x,ch)
        return x,rows,atw,heads
    x,rows,atw,heads=ring(tour); lines=Counter()
    for i,l in lead.items():
        for b in range(1,8):
            x2=R; p=[b]
            for ch in l+[]: x2=ap(x2,ch); p.append(x2.index(R[b]))
            lines[tuple(p)]+=1
    best=None
    for k,h in enumerate(heads):
        if h[6:]!='78': continue
        y,rw,_,_=ring(tour[k:]+tour[:k]); assert y==R
        m=sum((r[:4] in runs)+(r[4:] in runs) for r in rw); b=Counter(r[4:] for r in rw); fr=Counter(r[:4] for r in rw); q='13572468' in rw
        z=(m+b['6578'],m,b['5678'],b['8765'],b['6578'],fr['5678']+fr['8765'],q,k)
        if best is None or z>best: best=z
    ok=x==R and len(rows)==5152 and len(set(rows))==5152 and sum(map(len,atw.values()))==1127
    sig=sorted({(n//8 if 0 else a) for a in []})
    print(('TRUE ' if ok else 'NOT PROVED ')+re.search(r'SOLUTION: ([^:]*)',sol).group(1),'| changes',len(rows),'different',len(set(rows)),'round block',x==R,'ATW',sum(map(len,atw.values())),'| different leads',len(lines),'of 161 | 4-runs %d, 5678 %d, 8765 %d, 6578 %d at back, 5678/8765 front %d, queens %s, start lead %d'%best[1:])
    if show:
        k=best[7]; t=tour[k:]+tour[:k]; print('methods:'); [print('  ',chr(65+i),ms[i][0],txt[i]) for i in range(23)]; print(''.join(m+c for m,c in t))
    return ok
if __name__=='__main__':
    r=[prove(s) for s in sols]; print('proved',sum(r),'of',len(r))
    if r: prove(sols[0],True)
