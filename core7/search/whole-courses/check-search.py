"""Checks that the whole-course search leaves nothing out. David B Wilson's exact six-method peal must be found, and blocks found with four whole courses must all be found again when one, two or three of those methods are declared split. Takes several minutes."""
import os,re,subprocess,concurrent.futures as cf
HERE=os.path.dirname(os.path.abspath(__file__)); WILSON="E-Y'E-CCCCCCC-O-BBBBBBB'O-SE-OOOOOOO-EEEEEEE'SSS'SSS-SE-YYYYYYY'BS'E"
def canon(s): q=re.findall(r"[A-Z][-']?",s); return min(''.join(q[i:]+q[:i]) for i in range(len(q)))
def run(whole,split,most,shard=0,shards=1,only=None):
    r=subprocess.run(['nice',HERE+'/whole-and-split',whole,split,'-',str(most),'1000',str(shard),str(shards)],capture_output=True,text=True,env={**os.environ,**({'ONLY':only} if only else {})}); assert 'EARLY' not in r.stderr; return {canon(l.split()[2]) for l in r.stdout.splitlines()}
print("Wilson's peal found:",canon(WILSON) in run('BCEYO','S',53,only='31,38,7,26,20'))
with cf.ThreadPoolExecutor(6) as p:
    for split,most,shards in (('Y',31,1),('SY',31,30),('ESY',30,14)):
        known=run('CESY','-',most); whole=''.join(m for m in 'CESY' if m not in split); found=set().union(*p.map(lambda k:run(whole,split,most,k,shards),range(shards))); print(f'{split} split, {most} leads: {len(known)} known, {len(known-found)} missed')
