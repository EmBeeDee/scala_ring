# cands.py PKL OUTPREFIX 5678,8765,RUNS,METHOD...: write the line of each set with these figures, for prove.sh
import pickle,sys,glob,re
out=pickle.load(open(sys.argv[1],'rb')); n=0
for a in sys.argv[3:]:
    w=tuple(map(int,a.split(','))); o=[o for o in out if tuple(o[0][1:5])==w]; h=' '.join(o[0][-1].split()) if o else None
    if not h: print('none',a); continue
    L=[l for f in glob.glob('*/T70*.out')+glob.glob('h18/[NXYG]*.out')+glob.glob('v23/[GM]*.out') for l in open(f) if ' '.join(l.split('|')[1].split())==h]
    open('%s%d.out'%(sys.argv[2],n),'w').write(L[0]); print('%s%d.out'%(sys.argv[2],n),L[0].split('|')[0]); n+=1
