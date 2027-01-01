"""Lays out a three-part composition as one CompLib part: a calling grid with a Methods column in which +1[..]+2[..]+3[..] gives each part its own methods and ±3[old,new] replaces methods in one part. Proves the layout by reading it back part by part and ringing it."""
import sys,itertools
from complib import *
def parts(t):
    ld,cs=calls(t); ps=[re.findall(r"[A-Z][-']?",bare(p)) for p in t.split('|') if p.strip()]; n=0; out=[]
    for p in ps: out.append((''.join(x[0] for x in p),[(k,s,i-n) for k,s,i in cs if n<=i<n+len(p)],ld[n+len(p)][0] if n+len(p)<len(ld) else R)); n+=len(p)
    return out
def rows3(ps,cols):
    """rows of the grid, each with its calls and the methods of each part between them, split at the calls; leads after the last call join the last row"""
    assert all([c[:2] for c in p[1]]==[c[:2] for c in ps[0][1]] for p in ps); rows=[]; last=9
    for n,(k,s,_) in enumerate(ps[0][1]):
        j=cols.index(k)
        if j<last: rows.append(({},[]))
        rows[-1][0][k]=rows[-1][0].get(k,'')+s; last=j; rows[-1][1].append([p[0][(p[1][n-1][2]+1 if n else 0):p[1][n][2]+1] for p in ps])
    if any(p[1][-1][2]+1<len(p[0]) for p in ps): rows[-1][1].append([p[0][p[1][-1][2]+1:] for p in ps])
    return rows
def one(a):
    if a[0]==a[1]==a[2]: return a[0]
    if a[0]==a[1]: return f'±3[{a[0]},{a[2]}]'
    if a[0]==a[2]: return f'±2[{a[0]},{a[1]}]'
    if a[1]==a[2]: return f'±1[{a[1]},{a[0]}]'
    return f'±2|3[{a[0]},+2[{a[1]}]+3[{a[2]}]]'
def odd(a):
    """the one part whose methods differ from the other two, or None"""
    k=[i for i in range(3) if a[(i+1)%3]==a[(i+2)%3]!=a[i]]; return k[0] if len(k)==1 else None
def across(a,b):
    """whether two neighbouring stretches are changed in the same part within five leads from end to end, so that one bracket can hold both"""
    p=odd(a)
    if p is None or p!=odd(b): return False
    o,n=a[(p+1)%3],a[p]; i=0
    while i<min(len(o),len(n)) and o[i]==n[i]: i+=1
    u,v=b[(p+1)%3],b[p]; j=0
    while j<min(len(u),len(v)) and u[-1-j]==v[-1-j]: j+=1
    return max(len(o),len(n))-i+max(len(u),len(v))-j<=5
def cell(segs):
    """joins the leads of a row, putting each run of leads that varies between one call and the next in its own bracket, or one bracket across the call when both runs are short"""
    out='';i=0
    while i<len(segs):
        if i+1<len(segs) and across(segs[i],segs[i+1]):
            a=[x+y for x,y in zip(segs[i],segs[i+1])]; p=odd(a); o,n=a[(p+1)%3],a[p]; x=0
            while x<min(len(o),len(n)) and o[x]==n[x]: x+=1
            y=0
            while y<min(len(o),len(n))-x and o[-1-y]==n[-1-y]: y+=1
            out+=o[:x]+f'±{p+1}[{o[x:len(o)-y]},{n[x:len(n)-y]}]'+o[len(o)-y:]; i+=2
        else: out+=section(segs[i]); i+=1
    return out
def section(a):
    runs=[]
    def add(kind,a):
        if runs and runs[-1][0]==kind: runs[-1][1]=[x+y for x,y in zip(runs[-1][1],a)]
        else: runs.append([kind,list(a)])
    if len({len(x) for x in a})==1:
        for m in zip(*a): add('=' if m[0]==m[1]==m[2] else 'v',m)
    else: add('v',a)
    i=1
    while i<len(runs)-1:
        if runs[i][0]=='=' and len(runs[i][1][0])<=1 and runs[i-1][0]==runs[i+1][0]=='v': runs[i-1:i+2]=[['v',[x+y+z for x,y,z in zip(runs[i-1][1],runs[i][1],runs[i+1][1])]]]
        else: i+=1
    return ''.join(one(a) for _,a in runs)
def read(cell,p):
    cell=re.sub(r'±2\|3\[(\w+),((?:\+\d\[\w+\])+)\]',lambda m:m[1] if p==1 else m[2],cell); s=re.sub(r'±(\d)\[(\w+),(\w+)\]',lambda m:m[3] if int(m[1])==p else m[2],cell); return re.sub(r'\+(\d)\[(\w+)\]',lambda m:m[2] if int(m[1])==p else '',s)
def ring3(cols,rows,h=R):
    """rings the three parts from the grid alone: each call is made the next time it puts the tenor in its position"""
    out=''
    for p in (1,2,3):
        q=[(k,c) for calls,_ in rows for k in cols for c in calls.get(k,'')]
        for m in ''.join(read(c,p) for _,c in rows):
            c=None
            if q:
                call='-' if q[0][1]=='-' else "'"
                if at(h,m,call)==PLACE[q[0][0]]: q.pop(0); c=call
            out+=m+(c or ''); h=nxt(h,m,c)
        assert not q
    return out
if __name__=='__main__':
    t=open(sys.argv[1]).read().strip(); ps=parts(t); used=[k for k in PLACE if any(c[0]==k for c in ps[0][1])]; best=None
    for cols in itertools.permutations(used):
        if cols[-1]!='H': continue
        r=rows3(ps,cols); g=[(c,cell(s)) for c,s in r]
        try: ok=ring3(cols,g)==bare(t)
        except AssertionError: ok=False
        k=(not ok,sum(m.count('±') for _,m in g),len(g),cols.index('M') if 'M' in cols else 9)
        if best is None or k<best[0]: best=(k,cols,g,ok)
    _,cols,g,ok=best; print('part end',ps[0][2],'; rings back to the proved peal:',ok); s=score(ring3(cols,g)); print({k:s[k] for k in('length','repeats','atw','round','com','bobs','singles')})
    out='\t'.join(cols)+'\tMethods\n'+''.join('\t'.join(c.get(k,'').replace("'",'s') for k in cols)+'\t'+m+'\n' for c,m in g); print(out); open(sys.argv[2],'w').write(out)
