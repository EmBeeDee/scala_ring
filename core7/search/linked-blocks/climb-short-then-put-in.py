"""Cold search, then restarts from the states with the lowest score (clashes and missing work together) at lower temperatures; begins again elsewhere when it stops improving."""
import os,sys; HERE=os.path.dirname(os.path.abspath(__file__)); TOP=os.path.dirname(os.path.dirname(HERE)); sys.path[:0]=[HERE,os.path.join(TOP,'tools')]
import subprocess,sys,time,random
name,plan,hole,seed,secs=sys.argv[1],sys.argv[2],sys.argv[3],int(sys.argv[4]),float(sys.argv[5]); warm=sys.argv[6] if len(sys.argv)>6 else None
t0=time.time(); log=open(f'{name}.log','w'); out=open(f'{name}.peals','w'); rnd=random.Random(seed)
def note(s): log.write(f'{time.time()-t0:.0f}s {s}\n'); log.flush()
def run(args,tag):
    a=['nice',HERE+'/seven-courses-plus-inserted','wE=1.5','wO=1.0','least=146','most=155','from='+HERE+'/linked-starts.txt','pool=3000',f'plan={plan}',f'hole={hole}','near=1','wc=1.1']+args
    with open(f'{name}.{tag}.txt','w') as o, open(f'{name}.{tag}.err','w') as e: rc=subprocess.run(a,stdout=o,stderr=e).returncode
    if rc: note(f'failed {rc}')
    st=[];p=[]
    for l in open(f'{name}.{tag}.txt'):
        if l.startswith('STATE '): st.append((float(l.split()[1]),l))
        elif l.count('|')==3 and l[0]!='N': p.append(l)
    st.sort()
    with open(f'{name}.ins.in','w') as o: o.writelines(l for _,l in st[:700])
    r=subprocess.run(['nice',HERE+'/put-a-run-in','5','9',f'{name}.ins.in'],capture_output=True,text=True); got=[l+'\n' for l in r.stdout.split('\n') if '|' in l]
    if got:
        with open(f'{name}.made','a') as o: o.writelines(got)
        note(f'MADE {len(got)}')
    e=r.stderr.split('\n'); note('with a run put in: '+e[0]); open(f'{name}.nearins','a').write(e[0]+' '+(e[1] if len(e)>1 else '')+'\n'); return st,p
def keep(p):
    if p: out.writelines(p); out.flush(); note(f'PEALS {len(p)}')
import glob
while time.time()-t0<secs:
    seed+=1
    if warm: best,w=99,open(warm).read().splitlines(True); warm=None
    else: st,p=run([f'seed={seed}','secs=25','T1=0.13','T0=0.42','R=12'],'cold'); keep(p); best=st[0][0]; w=[l for _,l in st]; note(f'cold {best:.1f}')
    stuck=0; k=0
    while stuck<3 and time.time()-t0<secs:
        open(f'{name}.warm','w').writelines(w); seed+=1; k+=1; hot=[.36,.30,.26,.33][k%4]+.04*stuck
        st,p=run([f'warm={name}.warm',f'seed={seed}',f'secs={20 if best>4.2 else 40}',f'T0={hot}','T1=0.1',f'R={10 if best>4.2 else 14}'],'warm'); keep(p); m=st[0][0]; note(f'warm {m:.1f} (hottest {hot:.2f})')
        if m<best-.05: best=m;stuck=0;w=[l for _,l in st]; open(f'{name}.best','a').writelines(w[:30])
        else:
            stuck+=1
            if m<best+.3: w=[l for _,l in st]
        if k==3 and best>5.0: break
    open(f'{name}.fam','a').writelines(w[:40]); note(f'family ends at {best:.1f}')
