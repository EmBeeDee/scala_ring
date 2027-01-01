# top.py VERSION N: the best N sets of a version by each of three weightings, written to night/top-VERSION.out for choose.py
import re,glob,sys
v,n=sys.argv[1],int(sys.argv[2]); S={}
for f in glob.glob('v23/F[123]-%s-*.out'%v):
    for l in open(f):
        m=re.match(r'\s*([\d.]+)s?\s+(\d+)\s+\((\d+)/(\d+)\).*?stiff ([\d.]+) false (\d+)',l)
        if m: S[l.split('|')[1].strip()]=(int(m[2]),int(m[3]),int(m[4]),float(m[5]),int(m[6]),l)
keep=set()
for w in ((.2,.5,.6),(.15,.4,1.1),(.05,.3,1.5)):
    keep|=set(sorted(S,key=lambda h:-(w[0]*S[h][0]+w[1]*S[h][1]+w[2]*S[h][2]-.3*S[h][3]-.1*S[h][4]))[:n])
open('night/top-%s.out'%v,'w').writelines(S[h][5] if S[h][5].endswith('\n') else S[h][5]+'\n' for h in keep); print(v,len(S),'sets',len(keep),'kept')
