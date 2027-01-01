exec(open('joins.py').read().split("print('ways for")[0]); T=open('joins.py').read(); exec(T[T.index("R='12345678'"):T.index("print('bob Q sets'")])
idx={c:i for i,c in enumerate(POS)}
with open('bobsets.txt','w') as f:
    for l,q in bobs:
        if next(iter(q)) in idx: f.write(' '.join(str(idx[c]) for c in q)+'\n')
for n in (6,7,8,9,10,11,12):
    all_={}
    for l in open('sets%d.txt'%n):
        m,w=map(int,l.split()); cs=[POS[i] for i in range(60) if m>>i&1]
        for by in POS:
            d=dict(zip('53246',by)); k=sum(1<<idx[''.join(d[b] for b in c)] for c in cs); all_[k]=min(w,all_.get(k,9))
    print('size',n,'course sets of one sign',len(all_),'most leads a method must ring in one course',Counter(all_.values()))
    open('all%d.txt'%n,'w').writelines('%d\n'%k for k in all_)
