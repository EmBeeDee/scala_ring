import re
t=open('/tmp/atw23/compositions.md').read(); t=t[t.index('## 5.'):]
calls=''.join(re.findall(r'^\d{5}  ([A-Z\-s]+)$',t,re.M)); cos=re.findall(r'^(\d{5})  ',t,re.M); grp=dict(re.findall(r'^\| ([A-Z]) \| ([a-f]) ',t,re.M))
src=open('plan5.py').read(); pre=src[src.index("R='12345678'"):src.index("def sign(co)")]; exec(pre)
def sign(c): return sum(c[i]>c[j] for i in range(5) for j in range(i+1,5))%2
x=R; rec=[]
for a,c in re.findall(r'([A-Z])([-s]?)',calls):
    co,l=cl(x); rec.append((a,c,co,l)); o='abcdef'.index(grp[a])+1; x=ap(ap(comp(x,PL[o]),'12'),{'-':'14','s':'1234','':'12'}[c])
print('round',x==R,len(rec),rec[0]); at={(co,l):a for a,c,co,l in rec}
seen=[co for _,_,co,_ in rec]; vis=[c for i,c in enumerate(seen) if i==0 or seen[i-1]!=c]; print('matches file',vis==cos)
M={}
for (co,l),a in at.items(): M.setdefault(a,{})[l]=co
for name,ls in (('nine','ABCDEFGHI'),('seven1','JKLMNOP'),('seven2','QRSTUVW')):
    cs=sorted({c for m in ls for c in M[m].values()}); print('\n',name,'sign','+' if sign(cs[0])==sign('53246') else '-',len(cs),'fixed bells',[i for i in range(5) if len({c[i] for c in cs})==1])
    for c in cs:
        o='abcdef'.index; l=0; s=''
        for _ in range(7): s+=at[c,l]; l=(l+o(grp[at[c,l]])+1)%7
        print('  ',c,' '.join(at[c,l] for l in range(7)),'  plain:',s)
    for m in ls: print('   ',m,grp[m],' '.join(M[m][l] for l in range(7)),len(set(M[m].values())))
def cyc(m): return [M[m][l] for l in range(7)]
def shift(a,b): return [k for k in range(7) if all(cyc(b)[l]==cyc(a)[(l+k)%7] for l in range(7))]
print('shifts from B',{m:shift('B',m) for m in 'ABCDEFGHI'},'from H',{m:shift('H',m) for m in 'ABCDEFGHI'})
print('shared courses of B and H cycles',len(set(cyc('B'))&set(cyc('H'))),'together',len(set(cyc('B'))|set(cyc('H'))))
print('calls by lead',[(c,l) for c in '-s' for l in sorted({rec[(i+1)%161][3] for i,r in enumerate(rec) if r[1]==c})])
