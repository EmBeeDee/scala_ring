"""Overnight search for new callings. Two kinds of start: blocks begun from nothing, and blocks made by shaking a good calling hard and letting it settle elsewhere. Starts which settle well are climbed, then pressed with weights which change from round to round; a calling which gives a peal is then worked on for music. Callings already worked out are left alone. Arguments: name start-kind(cold or shaken) music-weight seed seconds."""
import os,sys; HERE=os.path.dirname(os.path.abspath(__file__)); TOP=os.path.dirname(os.path.dirname(HERE)); sys.path[:0]=[HERE,os.path.join(TOP,'tools')]
import os,glob
import sys as _s; kind=_s.argv.pop(2)
exec(open(os.path.join(HERE,'long-run-musical.py')).read().split("def run(args)")[0])
def calling(z):
    """The spacing and kind of the calls round one part, whichever lead it is written from."""
    c=[p for p in z.split('|') if p.strip() and '(' not in p]; p=min(c,key=lambda p:len(re.sub('[^A-Z]','',p))); it=re.findall(r"([A-Z{}\[\]]+)([-'])",p); k=[len(re.sub('[^A-Z]','',x))*10+(y=='-') for x,y in it]; k[0]+=10*len(re.sub('[^A-Z]','',re.split(r"[-']",p)[-1])); return min(tuple(k[i:]+k[:i]) for i in range(len(k)))
from strip_the_change import strip as take_out
REALOUT=OUT; OUT='/dev/null'
for p in 'TUVWXY': offer([open(TOP+f'/peals/{p}.txt').read().split('\n')[0]],'known')
for l in open(TOP+'/results/found-musical-run.txt'): offer([l.split(' : ')[1].strip()],'known')
OUT=REALOUT; known=set(best); note(f'{len(known)} known callings, best {max(best.values()):.1f}')
donors=[open(f).read().splitlines(True) for f in sorted(glob.glob('donors/*.list'))]; zof=lambda l:re.match(r'STATE \S+ (.*?)(?: #|\s*$)',l)[1]
done=known|{calling(zof(d[0])) for d in donors}; tally=dict(starts=0,back=0,settled=0,pressed=0,won=0)
def batch(w,secs,T0,T1,mus,vary=False):
    a=['nice',HERE+'/seven-courses-plus-inserted-musical',f'from={name}.lb','pool=3000','plan=1','hole=1','near=1','keepE=99',f'secs={max(4,min(secs,left())):.0f}',f'T0={T0:.2f}',f'T1={T1}','R=12',f'wMu={mus:.3f}',f'seed={rnd.randrange(10**8)}']
    a+=[f'wc={rnd.choice([.9,1.1,1.4])}',f'wE={rnd.choice([.8,1.5,2.2])}',f'wO={rnd.choice([.5,1.0,1.8])}',f'wr={rnd.choice([1.2,1.5,2.0])}'] if vary else ['wc=1.1','wE=1.5','wO=1.0']
    if w: open(f'{name}-current.list','w').writelines(w[:1500]); a.append(f'warm={name}-current.list')
    r=subprocess.run(a,capture_output=True,text=True); O=r.stdout.splitlines()
    if r.returncode or 'BAD' in r.stderr: note(f'FAILED {r.returncode} {r.stderr[-200:]}'); time.sleep(5); return None
    P=sorted((l.split(' ',2) for l in O if l.startswith('PEAL')),key=lambda x:-float(x[1]))[:3000]; offer([x[2] for x in P],'two substitutions')
    st=sorted((float(l.split()[1]),l+'\n') for l in O if l.startswith('STATE'))
    st=[x for x in st if calling(zof(x[1])) not in done]
    if not st: return None
    near=sorted((float(l.split('#')[1].split()[0]),l) for _,l in st)[:400]; n=len(P)
    if near[0][0]<=3.7 or vary:
        open(f'{name}-near.list','w').writelines(l for _,l in near); f=subprocess.run(['nice',HERE+'/change-a-run','4','6',f'{name}-near.list'],capture_output=True,text=True); F=f.stdout.splitlines(); n+=len(F); offer(F if len(F)<=3000 else rnd.sample(F,3000),'three substitutions')
    return st[0][0]+mus*REF,near[0][0],[l for _,l in st],n
loaded=set()
def polish(w,keep,k):
    """Works on the music of a calling which gives peals until five batches running bring nothing better, then offers it to all the searches for shaking."""
    idle=j=0
    while idle<PATIENCE and left()>10:
        was=best.get(k,0); b=batch(w if j%5 else keep,40,rnd.choice([.28,.34,.40,.44]),.1,rnd.choice([.03,.05,.07])); j+=1
        if b: w=[l for l in b[2] if calling(zof(l))==k] or keep
        idle=0 if best.get(k,0)>was+.05 else idle+1
    own=[l for l in w if calling(zof(l))==k] or [l for l in keep if calling(zof(l))==k]
    if own: open(f'donors/part-{name}','w').writelines(own[:300]); os.rename(f'donors/part-{name}',f'donors/won-{best.get(k,0):.1f}-{name}-{len(done)}.list')
    note(f'worked out, best {best.get(k,0):.1f} after {j} batches: {k}')
def stripped(k):
    """Starting states on a calling, made from its peals on file by taking the one more change out."""
    L=[x.split(' : ')[-1].strip() for x in open(OUT)]; L=[take_out(z) for z in L if calling(z)==k]; return [f'STATE 0 {z} #0 0\n' for z in dict.fromkeys(x for x in L if x)]
def choose():
    """Mostly a calling which gives peals, the more musical of two drawn; otherwise a near miss."""
    for f in glob.glob('donors/won-*.list'):
        if f not in loaded: loaded.add(f); done.add(calling(zof(open(f).readline())))
    f=max(rnd.choices(sorted(loaded),k=2),key=lambda f:float(f.split('-')[1])) if loaded and rnd.random()<.7 else rnd.choice(sorted(glob.glob('donors/[0-9]*.list'))); return f[7:-5],open(f).read().splitlines(True)
PATIENCE=int(os.environ.get('PATIENCE','5')); SHAKES=eval(os.environ.get('SHAKES','[(.6,1),(.7,1),(.7,2),(.8,2)]'))
def shake(w,hot,long):
    """Where a dozen copies of a good block stand after a spell of free movement."""
    open(f'{name}-current.list','w').writelines(w); r=subprocess.run(['nice',HERE+'/seven-courses-plus-inserted-musical',f'from={name}.lb','pool=200','plan=1','hole=1','near=1','last=1',f'secs={long}',f'T0={hot}',f'T1={hot*.8:.2f}','R=12',f'warm={name}-current.list',f'seed={rnd.randrange(10**8)}'],capture_output=True,text=True)
    return [l+'\n' for l in r.stdout.splitlines() if l.startswith('STATE') and calling(zof(l)) not in done]
choose()
if os.environ.get('FIRST') and name==os.environ['FIRST'].split(':')[0]:
    for f in os.environ['FIRST'].split(':')[1].split(','):
        w=open(f).read().splitlines(True); k=calling(zof(w[0])); note(f'working on {f}: {k}'); polish(w,w,k); done.add(k)
while left()>10:
    tally['starts']+=1
    if kind=='cold': b=batch(None,25,.42,.13,wMu)
    else:
        d,lines=choose(); hot,long=rnd.choice(SHAKES); b=shake(lines,hot,long)
        if b: b=batch(b,20,.40,.13,wMu)
    if not b: tally['back']+=1; continue
    c,e,w,n=b; k=calling(zof(w[0])); stuck=i=0; tot=n; before=set(best)
    if k in done: note(f'settled on a calling already worked{f" from {d} at {hot} for {long}" if kind!="cold" else ""}'); continue
    while stuck<3 and left()>10:
        i+=1; b=batch(w,20 if c>4.2 else 35,(.36,.30,.26,.33)[i%4]+.04*stuck,.1,wMu)
        if not b: break
        tot+=b[3]
        if b[0]<c-.05: c,w,stuck=b[0],b[2],0; e=min(e,b[1])
        else:
            stuck+=1; w=b[2] if b[0]<c+.3 else w
        if i==3 and c-wMu*12>5.5: break
    k=calling(zof(w[0])); tally['settled']+=1
    if (e<=3.2 or tot) and k not in done:
        tally['pressed']+=1; keep=w
        for j in range(12):
            if left()<10 or tot: break
            b=batch(keep if j%4==0 else w,25,rnd.choice([.28,.34,.40]),.08,wMu*rnd.choice([0,.5,1]),True)
            if b: w=b[2]; e=min(e,b[1]); tot+=b[3]
        if tot:
            for k in sorted(set(best)-before-done,key=lambda k:-best[k])[:3]:
                tally['won']+=1; note(f'NEW CALLING gives peals: {k}'); own=[l for l in keep+w if calling(zof(l))==k] or stripped(k)
                if own: polish(own,own,k)
                done.add(k)
            k=calling(zof(w[0]))
        done.add(k); open(f'{name}-pressed.list','a').writelines(w[:60])
    note(f'{kind}{f" {d} at {hot} for {long}" if kind!="cold" else ""}: nearest {e:.1f}, cost {c:.1f}, peals {tot}; {tally}')
new={k:v for k,v in best.items() if k not in known}; note(f'finished; {tally}; {len(new)} new callings with peals, best {max(new.values(),default=0):.1f}')
