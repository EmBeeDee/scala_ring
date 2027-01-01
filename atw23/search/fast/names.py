import re
from collections import Counter,defaultdict
LIB='/tmp/atw23/search/methodlib/'
def full(p):
    q=set(p)
    if min(map(int,p))%2==0: q.add('1')
    if max(map(int,p))%2==1: q.add('8')
    return ''.join(sorted(q))
def half(s): return tuple('-' if t=='-' else full(t) for t in re.findall(r'-|\d+',s))
NAMES=defaultdict(list); other=Counter(); odd=[]
for f,cl in (('S8','Surprise'),('D8','Delight')):
    for l in open(LIB+f,encoding='latin-1'):
        l=l.rstrip('\r\n')
        if not l or l.startswith('***'): continue
        m=re.fullmatch(r'(.*\S)\s+(\S+)\s+(&\S+)',l)
        if not m: odd.append(l); continue
        h=half(m[3][1:])
        if len(h)!=16: odd.append(l); continue
        le='12' if re.fullmatch('[a-f]',m[2]) or m[2].startswith('z') and False else '18' if re.fullmatch('[g-m]',m[2]) else '?'; NAMES[h,le].append((m[1],cl)); other[le]+=1
def name(hs,le='12'): return NAMES.get((half(hs),le),[])
if __name__=='__main__':
    print('entries by lead end',dict(other),'| not read:',len(odd),odd[:6]); ini=Counter(re.sub(r'[^A-Za-z]','',n)[:1].upper() for v in NAMES.values() for n,_ in v); print('initials',dict(sorted(ini.items()))); print('names not starting with a letter:',[n for v in NAMES.values() for n,_ in v if not n[0].isalpha()][:12]); print('same half lead, two names:',sum(len(v)>1 for v in NAMES.values()))
    t=open('/tmp/atw23/compositions.md').read()
    for s in t.split('\n## ')[1:]:
        r=re.findall(r'^\| ([A-Z]) \| ([a-m]) \| (\S+) \| (\d+)',s,re.M); f=[(a,n[0]) for a,g,h,le in r for n in name(h,le)]; g=[(a,n[0]) for a,_,h,le in r for n in name(h,'18' if le=='12' else '12')]
        print(s.split('\n')[0][:62],'|',len(r),'methods; named:',f,'; same but for the lead end:',g)
