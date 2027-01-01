"""Long search for a three-part peal with inserted courses. Cold searches start new families; the best families are taken up again, hotter and for longer; and each good set of states is offered to the two finishing programs. Every peal is proved before it is written out."""
import os,sys; HERE=os.path.dirname(os.path.abspath(__file__)); TOP=os.path.dirname(os.path.dirname(HERE)); sys.path[:0]=[HERE,os.path.join(TOP,'tools')]
import subprocess,sys,time,random,re
from prover import prove,R
name,plans,short,seed,secs=sys.argv[1],sys.argv[2].split(','),sys.argv[3]=='short',int(sys.argv[4]),float(sys.argv[5])
OUT='found-long-run.txt'
t0=time.time(); log=open(f'{name}.log','w'); rnd=random.Random(seed); known=set(); fams=[]
def left(): return secs-(time.time()-t0)
def note(s): log.write(f'{time.time()-t0:.0f}s {s}\n'); log.flush()
b=open(HERE+'/linked-starts.txt').read().splitlines(True); rnd.shuffle(b); open(f'{name}.lb','w').writelines(b[:3000])
def peals(lines,how):
    for l in lines:
        if '|' not in l or l.startswith(('NEAR','STATE')): continue
        t=re.sub(r"[^BCESYLO'-]",'',l)
        if t in known: continue
        known.add(t); e,n,rep,atw,_,_=prove(t,1)
        if e==R and rep==0 and len(atw)==343 and n<=5184:
            note(f'PEAL {n} {how}')
            with open(OUT,'a') as f: f.write(f'{name} {how} {n} : {l.strip()}\n')
        else: note(f'NOT PROVED {e} {n} {rep} {len(atw)} {how}')
def run(args,plan):
    seed_=rnd.randrange(10**8); a=['nice',HERE+'/seven-courses-plus-inserted',f'from={name}.lb','pool=3000',f'plan={plan}','hole=1','near=1','wc=1.1','wE=1.5','wO=1.0',f'seed={seed_}']+(['least=146','most=155'] if short else [])+args
    r=subprocess.run(a,capture_output=True,text=True); L=r.stdout.splitlines(True)
    if r.returncode or 'BAD' in r.stderr: note(f'FAILED {r.returncode} {r.stderr[-200:]}'); return []
    if not short: peals(L,f'plan {plan}')
    st=sorted((float(l.split()[1]),l) for l in L if l.startswith('STATE'))
    if st and st[0][0]<=3.7: finish([l for _,l in st[:500]],plan)
    return st
def finish(L,plan):
    with open(f'{name}.fin','w') as o: o.writelines(L)
    r=subprocess.run(['nice',HERE+'/put-a-run-in','2','7',f'{name}.fin'],capture_output=True,text=True); peals(r.stdout.splitlines(True),f'plan {plan} and a run put in')
    m=re.search(r'nearest (\d+)',r.stderr); near=int(m[1]) if m else 99
    if near<=4: note(f'run put in: nearest {near}'); open(f'{name}.nearins','a').write(r.stderr)
    r=subprocess.run(['nice',HERE+'/change-a-run','7','7',f'{name}.fin'],capture_output=True,text=True); peals(r.stdout.splitlines(True),f'plan {plan} and one more change')
    m=re.search(r'nearest (\d+)',r.stderr); near=int(m[1]) if m else 99
    if near<=2: note(f'one more change: nearest {near}'); open(f'{name}.nearfix','a').write(r.stderr)
def climb(best,w,plan,hot,length):
    stuck=k=0
    while stuck<3 and left()>0:
        open(f'{name}.warm','w').writelines(w); k+=1; h=[hot,hot-.06,hot-.10,hot-.03][k%4]+.04*stuck; st=run([f'warm={name}.warm',f'secs={length if best>4.2 else 2*length}',f'T0={h:.2f}','T1=0.1',f'R={10 if best>4.2 else 14}'],plan)
        if not st: break
        m=st[0][0]
        if m<best-.05: best=m;stuck=0;w=[l for _,l in st]
        else:
            stuck+=1
            if m<best+.3: w=[l for _,l in st]
        if k==3 and best>5.0: break
    return best,w[:600]
for a in sys.argv[6:]: # families already known: plan:file
    p,f=a.split(':'); L=sorted((float(l.split()[1]),l) for l in open(f) if l.startswith('STATE'))[:600]; fams.append([L[0][0],[l for _,l in L],p,0])
n=0
while left()>0:
    old=[f for f in fams if f[0]<=4.3 and f[3]<4]
    if old and n%3==2: # a good family again
        f=min(old,key=lambda f:f[0]+.5*f[3]+rnd.random()*.6); f[3]+=1; was=f[0]; f[0],f[1]=climb(f[0],f[1],f[2],.44+.03*f[3],30); note(f'again {was:.1f} -> {f[0]:.1f} (plan {f[2]})')
    else:
        plan=plans[n%len(plans)]; st=run(['secs=25','T1=0.13','T0=0.42','R=12'],plan)
        if st: best,w=climb(st[0][0],[l for _,l in st],plan,.36,20); fams.append([best,w,plan,0]); fams.sort(key=lambda f:f[0]); del fams[14:]; note(f'family {best:.1f} (plan {plan}); best {" ".join(f"{f[0]:.1f}" for f in fams[:5])}')
    n+=1
    with open(f'{name}.best','w') as o:
        for f in fams[:8]: o.writelines(f[1][:40])
note('finished')
