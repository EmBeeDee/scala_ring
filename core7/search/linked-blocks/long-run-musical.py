"""Long search for musical three-part peals with one inserted course and one course differing by part, with at most one more change of up to four leads. Music counts in the search's scoring. Cold searches start new families, the best are taken up again hotter, and near misses go to the finishing program. Every peal written out is proved and rated over every start with the tenors together."""
import os,sys; HERE=os.path.dirname(os.path.abspath(__file__)); TOP=os.path.dirname(os.path.dirname(HERE)); sys.path[:0]=[HERE,os.path.join(TOP,'tools')]
import subprocess,sys,time,random,re
name,wMu,seed,secs=sys.argv[1],float(sys.argv[2]),int(sys.argv[3]),float(sys.argv[4]); warm=sys.argv[5:]; exec(open(os.path.join(HERE,'rate_starts.py')).read().split('o=[]')[0]); from prover import prove
OUT=__import__('os').environ.get('OUT','found-musical-run.txt'); REF=97; t0=time.time(); log=open(f'{name}.log','w'); rnd=random.Random(seed); fams=[]; best={}; seen=set()
def left(): return secs-(time.time()-t0)
def note(s): log.write(f'{time.time()-t0:.0f}s {s}\n'); log.flush()
b=open(HERE+'/linked-starts.txt').read().splitlines(True); rnd.shuffle(b); open(f'{name}.lb','w').writelines(b[:3000])
def toks(z): return [(x,y or None) for x,y in re.findall(r"([A-Z])([-']?)",re.sub(r"[^BCESYLO'-]",'',z))]
def calling(z):
    c=[p for p in z.split('|') if p.strip() and '(' not in p]; p=min(c,key=lambda p:len(re.sub('[^A-Z]','',p))); k=[len(re.sub('[^A-Z]','',x))*10+(y=='-') for x,y in re.findall(r"([A-Z{}\[\]]+)([-'])",p)]; return min(tuple(k[i:]+k[:i]) for i in range(len(k)))
def offer(L,how):
    """rates peals, and writes out each which is the best yet on its calling"""
    R0=[]
    for z in L:
        if z in seen: continue
        if len(seen)<400000: seen.add(z)
        r=rate(toks(z))
        if r[8] or r[9]: note(f'NOT TRUE {r[8]} {r[9]} {how} {z}'); continue
        R0.append((r[0],z))
    R0.sort(reverse=True); top={}
    for v,z in R0:
        k=calling(z)
        if top.setdefault(k,0)>=8: continue
        top[k]+=1; q=toks(z); h=R
        for i in range(len(q)):
            if h[6:] in('78','87') and (i==0 or q[i-1][1]):
                r=rate(q[i:]+q[:i])
                if r[0]>best.get(k,0)+.05:
                    e,n,rep,atw,_,_=prove(''.join(x+(y or '') for x,y in q),1)
                    if not(e==R and rep==0 and len(atw)==343 and n<=5184): note(f'NOT PROVED {e} {n} {rep} {len(atw)}'); break
                    best[k]=r[0]; note(f'PEAL {r[0]:.1f} back {r[1]} front {r[2]} rev {r[3]} runs {r[4]} com {r[5]} {how}')
                    with open(OUT,'a') as f: f.write(f'{r[0]:.1f} back {r[1]} front {r[2]} rev {r[3]} runs {r[4]} com {r[5]} {r[7]} fewest {min(r[6].values())} start {i} calling {abs(hash(k))%10**6} {name} {how} : {z}\n')
            h=nx(h,*q[i])
def run(args):
    a=['nice',HERE+'/seven-courses-plus-inserted-musical',f'from={name}.lb','pool=3000','plan=1','hole=1','near=1','wc=1.1','wE=1.5','wO=1.0','keepE=99',f'wMu={wMu}',f'seed={rnd.randrange(10**8)}']+args; r=subprocess.run(a,capture_output=True,text=True); L=r.stdout.splitlines()
    if r.returncode or 'BAD' in r.stderr: note(f'FAILED {r.returncode} {r.stderr[-200:]}'); return []
    P=sorted((l.split(' ',2) for l in L if l.startswith('PEAL')),key=lambda x:-float(x[1]))[:3000]; offer([x[2] for x in P],'two substitutions')
    st=sorted((float(l.split()[1]),l+'\n') for l in L if l.startswith('STATE')); near=[l for _,l in st if float(l.split('#')[1].split()[0])<=3.7][:400]
    if near:
        open(f'{name}.fin','w').writelines(near); r=subprocess.run(['nice',HERE+'/change-a-run','4','6',f'{name}.fin'],capture_output=True,text=True); L=r.stdout.splitlines(); m=re.search(r'nearest (\d+)',r.stderr); note(f'near misses {len(near)}, one change leaves {m[1] if m else "?"}')
        offer(L if len(L)<=3000 else rnd.sample(L,3000),'three substitutions')
    return st
def cost(st): return st[0][0]+wMu*REF
def climb(c,w,hot,length):
    stuck=k=0
    while stuck<3 and left()>0:
        open(f'{name}.warm','w').writelines(w); k+=1; h=[hot,hot-.06,hot-.10,hot-.03][k%4]+.04*stuck; st=run([f'warm={name}.warm',f'secs={length if c>4.2 else 2*length}',f'T0={h:.2f}','T1=0.1',f'R={10 if c>4.2 else 14}'])
        if not st: break
        m=cost(st)
        if m<c-.05: c=m;stuck=0;w=[l for _,l in st]
        else:
            stuck+=1
            if m<c+.3: w=[l for _,l in st]
        if k==3 and c>5.5: break
    return c,w[:600]
for f in warm:
    st=run([f'warm={f}','secs=15','T0=.42','T1=.1','R=12'])
    if st: fams.append([cost(st),[l for _,l in st[:600]],0]); note(f'known family {f} cost {fams[-1][0]:.1f}')
n=0
while left()>0:
    old=[f for f in fams if f[0]<=4.5 and f[2]<5]
    if old and (n%3==2 or (warm and n%3)):
        f=min(old,key=lambda f:f[0]+.5*f[2]+rnd.random()*.6); f[2]+=1; was=f[0]; f[0],f[1]=climb(f[0],f[1],.44+.03*f[2],30); note(f'again {was:.1f} -> {f[0]:.1f}')
    else:
        st=run(['secs=25','T1=0.13','T0=0.42','R=12'])
        if st: c,w=climb(cost(st),[l for _,l in st],.36,20); fams.append([c,w,0]); fams.sort(key=lambda f:f[0]); del fams[14:]; note(f'family {c:.1f}; best {" ".join(f"{f[0]:.1f}" for f in fams[:5])}')
    n+=1
note(f'finished; {len(best)} callings with peals, best {max(best.values(),default=0):.1f}')
