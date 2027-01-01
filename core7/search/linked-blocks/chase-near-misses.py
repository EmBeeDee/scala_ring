"""Works on one near miss at a time: warm searches around a block which is nearly a peal, returning to the original block often. The weights on missing work, falseness and music change from round to round, so that a block stuck under one set can move under another. Each batch goes to the finishing program, which may add one change of up to four leads. Arguments: name music-weight seed seconds warm-list; KEY in the environment is a stretch of the block by which the calling is known, and every starting block must have it."""
import os,sys; HERE=os.path.dirname(os.path.abspath(__file__)); TOP=os.path.dirname(os.path.dirname(HERE)); sys.path[:0]=[HERE,os.path.join(TOP,'tools')]
import os
exec(open(os.path.join(HERE,'long-run-musical.py')).read().split("for f in warm:")[0])
origin=open(warm[0]).read().splitlines(True); home=calling(re.match(r'STATE \S+ (.*?)( #|$)',origin[0].strip())[1]); cur=origin; key=os.environ['KEY']; note(f'start {len(origin)} blocks, {sum(key in l for l in origin)} on the calling wanted')
if not all(key in l for l in origin): sys.exit('wrong starting list')
low=99; rounds=0; fixlow=99
def short(z):
    q=toks(z); e,n,rep,atw,_,_=prove(''.join(x+(y or '') for x,y in q),1); return (343-len(atw)+rep/8,343-len(atw),rep,-rate(q)[4])
while left()>5:
    rounds+=1; again=rounds%4==1
    if again: cur=origin
    open(f'{name}-current.list','w').writelines(cur[:1500]); w=wMu*rnd.choice([0,.5,1,1.5]); L=min(left(),rnd.choice([20,30,45])); hot=rnd.choice([.26,.30,.34,.38,.42])
    a=['nice',HERE+'/seven-courses-plus-inserted-musical',f'from={name}.lb','pool=200','plan=1','hole=1','near=1','keepE=99',f'warm={name}-current.list',f'secs={L:.0f}',f'T0={hot}','T1=.08','R=12',f'wMu={w:.3f}',f'seed={rnd.randrange(10**8)}',f'wc={rnd.choice([.9,1.1,1.4])}',f'wE={rnd.choice([.8,1.5,2.2])}',f'wO={rnd.choice([.5,1.0,1.8])}',f'wr={rnd.choice([1.2,1.5,2.0])}',f'wf={rnd.choice([.5,.7])}']
    r=subprocess.run(a,capture_output=True,text=True); O=r.stdout.splitlines()
    if r.returncode or 'BAD' in r.stderr: note(f'FAILED {r.returncode} {r.stderr[-200:]}'); break
    P=sorted((l.split(' ',2) for l in O if l.startswith('PEAL')),key=lambda x:-float(x[1]))[:3000]; offer([x[2] for x in P],'two substitutions')
    st=sorted((float(l.split('#')[1].split()[0]),l+'\n') for l in O if l.startswith('STATE'))
    if not st: continue
    near=[l for _,l in st[:400]]; open(f'{name}.fin','w').writelines(near); f=subprocess.run(['nice',HERE+'/change-a-run','4','8',f'{name}.fin'],capture_output=True,text=True); F=f.stdout.splitlines(); m=re.search(r'nearest (\d+)',f.stderr); k=int(m[1]) if m else 99; fixlow=min(fixlow,k)
    offer(F if len(F)<=3000 else rnd.sample(F,3000),'three substitutions')
    s=[re.match(r'STATE \S+ (.*) #',l)[1] for l in near[:40]]; b=min(map(short,s)); same=sum(calling(z)==home for z in s); low=min(low,b[0]); cur=[l for _,l in st]
    note(f'round {rounds}{" from the start" if again else ""} T {hot} music {w:.3f}: missing {b[1]} repeats {b[2]} runs {-b[3]}; one change leaves {k}; same calling {same}/{len(s)}; lowest {low:.2f} and {fixlow}; peals {len(P)}+{len(F)}')
note(f'finished; {rounds} rounds, {len(best)} callings with peals, best {max(best.values(),default=0):.1f}, lowest {low:.2f} and {fixlow}')
