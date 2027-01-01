# front.py PKL...: trade-off between peal music and smooth, musical methods among ranked sets
import pickle,sys
A=[]
for f in sys.argv[1:]:
    for o in pickle.load(open(f,'rb')): A.append(o+(f.split('-')[-1][:-4],))
# fields: o[0]=(est,5678,8765,runs,method,openings,sections), [1] music, [3] section variety, [5],[6] biggest, [8] delight, [9] names, [11] 78s, [13] stiff, [15] false, [16] set
print(len(A))
seen=set()
def show(t,L,n=6):
    print('==',t,len(L))
    for o in L[:n]: print('  est %d 5678 %d 8765 %d runs %d method %d'%o[0][:5],o[1],o[3],o[5],'del',o[8],o[9],'stiff',o[13],'false',o[15],o[17])
q=lambda o:.2*o[0][4]-.6*o[13]-.1*o[15]
for lo,runs in ((54,181),(54,178),(54,175),(52,178),(52,175),(52,172),(50,175)):
    show('5678s+8765s >= %d, 4-runs >= %d'%(lo,runs),sorted([o for o in A if o[0][1]+o[0][2]>=lo and o[0][3]>=runs],key=lambda o:-q(o)),3)
for s in (32,33,34):
    show('5678s >= %d, runs >= 172'%s,sorted([o for o in A if o[0][1]>=s and o[0][3]>=172],key=lambda o:-q(o)),3)
show('smoothest musical',sorted(A,key=lambda o:-q(o)),3)
