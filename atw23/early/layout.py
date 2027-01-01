# Sets a proved composition out by course, from its most musical start.  Rings everything from the place notation.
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
runs={'1234','2345','3456','4567','5678','8765','7654','6543','5432','4321'}
def corder(h):
    o=[h[i-1] for i in (2,4,6,8,7,5,3)]; k=o.index('8'); o=o[k:]+o[:k]
    if o[1]!='7': o=[o[0]]+o[:0:-1]
    return ''.join(o)[2:] if o[1]=='7' else ''.join(o)
def layout(title,half,le,tour):
    """half: letter -> place notation, le: letter -> lead end places, tour: [(letter, '' | '-' | 's')]"""
    lead={k:pns(v)+pns(v)[:15][::-1] for k,v in half.items()}
    def ring(t):
        x=R; rows=[]; atw=set(); heads=[]
        for m,c in t:
            heads.append(x); atw|={(m,b,x.index(b)) for b in '2345678'}
            for ch in lead[m]+[{'':le[m],'-':{1,4},'s':{1,2,3,4}}[c]]: rows.append(x); x=ap(x,ch)
        return x,rows,atw,heads
    x,rows,atw,heads=ring(tour); assert x==R and len(rows)==len(set(rows))==5152 and len(atw)==1127
    lines=set()
    for k,l in lead.items():
        for b in R[1:]:
            y=R;p=[int(b)-1]
            for ch in l: y=ap(y,ch); p.append(y.index(b))
            lines.add(tuple(p))
    best=None
    for k,h in enumerate(heads):
        if h[6:]=='78':
            y,rw,_,_=ring(tour[k:]+tour[:k]); m=sum((r[:4] in runs)+(r[4:] in runs)+(r[4:]=='6578') for r in rw)
            if y==R and (best is None or m>best[0]): best=(m,k)
    t=tour[best[1]:]+tour[:best[1]]; x,rows,atw,heads=ring(t); b=Counter(r[4:] for r in rows); f=Counter(r[:4] for r in rows)
    com=sum(t[i][0]!=t[i-1][0] for i in range(1,161))
    out=['## '+title,'','5152 changes, 23 methods, 224 changes of each, %d changes of method, %d bobs, %d singles, all the work, %d different leads out of 161.'%(com,sum(c=='-' for _,c in t),sum(c=='s' for _,c in t),len(lines)),'',
      'Four-bell runs %d; 5678 at the back %d, 6578 %d, 8765 %d; 5678 or 8765 at the front %d%s.'%(sum((r[:4] in runs)+(r[4:] in runs) for r in rows),b['5678'],b['6578'],b['8765'],f['5678']+f['8765'],'; includes Queens' if '13572468' in rows else ''),'',
      'Each line is a coursing order (after 87) and the leads rung in it; `-` is a bob and `s` a single at the end of that lead.','','```']
    cur=None; line=''
    for (m,c),h in zip(t,heads):
        k=corder(h)
        if k!=cur:
            if cur: out.append(cur+'  '+line)
            cur=k; line=''
        line+=m+c
    out+=[cur+'  '+line,'```','','| | Group | Place notation (half lead) | Lead end |','|---|---|---|---|']
    G={'13527486':'abcdef'[0],'15738264':'b','17856342':'c','18674523':'d','16482735':'e','14263857':'f'}; E={}
    for i,g in enumerate('ghjklm'): pass
    for k in sorted(half):
        y=R
        for ch in lead[k]+[le[k]]: y=ap(y,ch)
        out.append('| %s | %s | %s | %s |'%(k,G.get(y,'?') if le[k]=={1,2} else 'g',half[k],''.join(map(str,sorted(le[k])))))
    return '\n'.join(out)+'\n',best
