"""Lays out a peal with one inserted course, one course differing by part and at most one more change as a CompLib grid, beginning at a given lead, and checks that the grid rings the same peal. Arguments: file holding the peal's line, lead to begin at, peal file to write, grid file to write."""
import os,sys; HERE=os.path.dirname(os.path.abspath(__file__)); TOP=os.path.dirname(os.path.dirname(HERE)); sys.path[:0]=[HERE,os.path.join(TOP,'tools')]
import sys,re; 
from complib import PLACE,at; from prover import nxt,prove,R; from strip_the_change import strip,SEVEN
F,start,outp,outg=sys.argv[1],int(sys.argv[2]),sys.argv[3],sys.argv[4]
z=open(F).readline().split(' : ')[-1].strip(); raw=[p.strip() for p in z.split('|') if p.strip()]; full=[re.sub(r"[^A-Z'-]",'',p) for p in raw]; n=lambda s:len(re.sub('[^A-Z]','',s))
st=[p.strip() for p in (strip(z) if '(' in z else z).split('|') if p.strip()]
holes=[re.search(r'\{(.*?)\}',p)[1] for p in st]; ins=next(i for i,p in enumerate(st) if '[' in p); course=re.search(r"\['(.*?)'\]",st[ins])[1]
chg=next((i for i,p in enumerate(raw) if '(' in p),None); base=re.sub(r'\{.*?\}','?',st[next(i for i in range(3) if i!=ins)])
plain=re.sub(r"\['.*?'\]",'',re.sub(r'\{.*?\}','?',st[ins])); assert plain==base
T=[]
for i,c in enumerate(base):
    if c in "-'": T[-1][1]=c
    elif c=='?': T.append(['?',None,{}])
    else: T.append([c,None,{}])
u=n(st[ins][:st[ins].index('[')]); u-= 0
if st[ins].index('{')<st[ins].index('['): u=u-len(holes[ins])+1
T[u-1][2]['ins']=ins
if chg is not None:
    a=n(re.sub(r"'[A-Z]{7}'(?=[A-Z])",'',raw[chg][:raw[chg].index('(')])); new=re.search(r'\((.*?)\)',raw[chg])[1]; rest=n(raw[chg][raw[chg].index(')')+1:]); total=n(base)
    hole_after='{' in st[chg][st[chg].index('{'):] and raw[chg].index('(')<re.search(holes[chg],raw[chg]).start(); rest=rest-len(holes[chg])+(0 if hole_after else len(holes[chg]))
    if ins==chg and raw[chg].index('(')<raw[chg].index(course): rest-=len(course)
    old=T[a:total-rest]; olds=''.join(t[0]+(t[1] or '') for t in old)
def leads(p):
    """structure element and written lead for every lead of part p"""
    o=[]; i=0
    while i<len(T):
        if chg==p and i==a:
            ms=re.findall(r"([A-Z])([-']?)",new); o+=[(i,m,c or None) for m,c in ms]; i+=len(old); continue
        m,c,x=T[i]
        if m=='?': o+=[(i,y,None) for y in holes[p]]; o[-1]=(i,o[-1][1],c)
        elif x.get('ins')==p: o.append((i,m,"'")); o+=[(i,y,None) for y in course]; o[-1]=(i,o[-1][1],"'")
        else: o.append((i,m,c))
        i+=1
    return o
L=[(p,)+x for p in range(3) for x in leads(p)]; assert ''.join(m+(c or '') for _,_,m,c in L)==''.join(full),'structure does not match'
p0,e0=L[start][:2]; assert start==0 or L[start-1][3]; order=list(range(e0,len(T)))+list(range(e0)); newpart=lambda p,e:((p-p0)%3 if e>=e0 else (p-p0-1)%3)+1
rot=L[start:]+L[:start]; parts=['','','']
for p,e,m,c in rot: parts[newpart(p,e)-1]+=m+(c or '')
assert ''.join(parts)==''.join(m+(c or '') for _,_,m,c in rot)
sym={'-':'-',"'":'s'}; inv={v:k for k,v in PLACE.items()}; cells=[]; methods=''; h=R; per={}
for e in order:
    m,c,x=T[e]
    if chg is not None and a<=e<a+len(old):
        if e==a: methods+=f'±{newpart(chg,e)}[{re.sub("[^A-Z]","",olds)},{re.sub("[^A-Z]","",new)}]'; assert not re.search("[-']",olds+new),'the change holds a call'
        h=nxt(h,m,c); cells.append(None); continue
    if m=='?':
        H={newpart(p,e):holes[p] for p in range(3)}; methods+=f'±2|3[{H[1]},+2[{H[2]}]+3[{H[3]}]]'
        for y in H[1][:-1]: h=nxt(h,y,None)
        m=H[1][-1]
    else: methods+=m
    if x.get('ins') is not None: q=newpart(x['ins'],e); cells.append((inv[at(h,m,"'")],f'+{q}[ss]')); methods+=f'+{q}[{course}]'
    if c: cells.append((inv[at(h,m,c)],sym[c])); methods+='\n'
    h=nxt(h,m,c)
rows=[]; cur={}; last=-1; text=''; seg=iter(methods.split('\n'))
for cell in (x for x in cells if x):
    k='MBWH'.index(cell[0])
    if k<last: rows.append((cur,text)); cur={}; text=''
    cur[cell[0]]=cur.get(cell[0],'')+cell[1]; last=k
    if '[' not in cell[1]: text+=next(seg)
text+=''.join(seg); rows.append((cur,text)); open(outg,'w').write('M\tB\tW\tH\tMethods\n'+'\n'.join('\t'.join(r.get(k,'') for k in 'MBWH')+'\t'+t for r,t in rows)+'\n'); open(outp,'w').write(' | '.join(re.sub(r"([-'])",r'\1 ',p).strip() for p in parts)+' |\n')
print(open(outg).read()); r=__import__('importlib').import_module('check-grid').ring(outg); print('grid rings the same peal:',[x==y for x,y in zip(r[0],parts)],r[1],'part lengths',[n(p) for p in parts]); e,N,rep,atw,_,_=prove(''.join(parts),1); print('comes round',e==R,'changes',N,'repeats',rep,'work',len(atw))
