"""Ranks three-part peals by the number of substitutions CompLib would list, then by 5678s. Each line of the files with three | is proved from scratch, set out as a CompLib grid, and read back."""
import sys,re,itertools
from complib3 import *
from prover import *
from score import RUNS
def lay(t):
    """the grid with fewest rows which rings back to the peal, or None when the parts are not called alike"""
    ps=parts(t); used=[k for k in PLACE if any(c[0]==k for c in ps[0][1])]; best=None
    for cols in itertools.permutations(used):
        if cols[-1]!='H': continue
        try:
            g=[(c,cell(s)) for c,s in rows3(ps,cols)]
            if ring3(cols,g)!=bare(t): continue
        except AssertionError: continue
        k=(len(g),cols.index('M') if 'M' in cols else 9)
        if best is None or k<best[0]: best=(k,cols,g,ps[0][2])
    return best and best[1:]
def ends(t):
    e,l,f,a,ld,rows=prove(bare(t),1); n=lambda s,w:sum(r[w:w+4]==s for r in rows)
    return n('5678',4),n('5678',0),n('8765',4)+n('8765',0),sum((r[:4] in RUNS)+(r[4:] in RUNS) for r in rows)
def study(t):
    g=lay(t)
    if g is None: return None
    cols,rows,end=g; s=score(t); m=[c for _,c in rows]; subs=[[(int(a),(b,d)) if a else (0,(e,f,h)) for a,b,d,e,f,h in re.findall(r'±(\d)\[(\w+),(\w+)\]|\+1\[(\w+)\]\+2\[(\w+)\]\+3\[(\w+)\]',c)] for c in m]; flat=[x for r in subs for x in r]
    changed=sum(max(map(len,x)) if len(set(map(len,x)))>1 else sum(len(set(y))>1 for y in zip(*x)) for _,x in flat); b,f,r,runs=ends(t)
    return dict(notes=len(flat),changed=changed,mixed=sum(len({x[0] for x in r}|{9 for x in r if not x[0]})>1 or any(not x[0] for x in r) for r in subs),back=b,front=f,rev=r,runs=runs,end=end[1:6],**{k:s[k] for k in('length','repeats','atw','round','com','longest','balance')},grid='\t'.join(cols)+'\tMethods\n'+''.join('\t'.join(c.get(k,'').replace("'",'s') for k in cols)+'\t'+x+'\n' for c,x in rows))
if __name__=='__main__':
    seen=set(); out=[]; bad=0
    for f in sys.argv[2:]:
        for l in open(f):
            t=re.sub(r'[\[\]{}]','',l).strip()
            if l.count('|')!=3 or l[0]=='~' or t in seen: continue
            seen.add(t); s=study(t)
            if s is None or s['repeats'] or s['atw']<343 or not s['round']: bad+=1
            else: out.append((s,t))
    out.sort(key=lambda x:(x[0]['notes'],x[0]['mixed'],-x[0]['back']-0.5*x[0]['front']+0.2*x[0]['changed'])); print(len(out),'true and called alike,',bad,'not')
    for s,t in out[:int(sys.argv[1])]: print(' '.join(f'{k} {v}' for k,v in s.items() if k!='grid')); print('  '+t)
