"""Runs the complete search over every choice of split methods and, if asked, of the method put in, each cut into shares so that no processor stands idle. Arguments: how many split, put in (0 or 1), most leads, shares, workers, name."""
import os,sys; HERE=os.path.dirname(os.path.abspath(__file__)); TOP=os.path.dirname(os.path.dirname(HERE)); sys.path[:0]=[HERE,os.path.join(TOP,'tools')]
import itertools,subprocess,concurrent.futures as cf,sys,time,re,random
k,put,most,sh,wk=map(int,sys.argv[1:6]); name=sys.argv[6]; M='BCESYLO'; t0=time.time(); log=open(name+'.log','w',buffering=1); out=open(name+'.found','w',buffering=1)
J=[(''.join(m for m in M if m not in s and m!=p),''.join(s),p,i) for s in itertools.combinations(M,k) for p in ([m for m in M if m not in s] if put else ['-']) for i in range(sh)]; random.Random(1).shuffle(J)
def run(j): r=subprocess.run(['nice',HERE+'/whole-and-split',*j[:3],str(most),'100000',str(j[3]),str(sh)],capture_output=True,text=True); return j,r
tot=dict(done=0,setups=0,blocks=0,peals=0,nodes=0,bad=0)
with cf.ThreadPoolExecutor(wk) as p:
    for f in cf.as_completed([p.submit(run,j) for j in J]):
        j,r=f.result(); m=re.search(r'blocks (\d+), peals (\d+); (\d+)M nodes',r.stderr); tot['done']+=1
        if r.returncode or not m or 'EARLY' in r.stderr: tot['bad']+=1; log.write(f'FAILED {j} {r.returncode} {r.stderr[-200:]}\n'); continue
        tot['blocks']+=int(m[1]); tot['peals']+=int(m[2]); tot['nodes']+=int(m[3])
        if r.stdout: out.write(''.join(f'{"-".join(map(str,j))} {l}\n' for l in r.stdout.splitlines()))
        log.write(f'{time.time()-t0:.0f}s {tot["done"]}/{len(J)} {j} {r.stderr.strip()[-90:]} | {tot}\n')
print(name,len(J),'shares',tot,f'{time.time()-t0:.0f} s')
