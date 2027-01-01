import io,contextlib,sys; sys.path.insert(0,'.')
with contextlib.redirect_stdout(io.StringIO()): exec(open('mb.py').read())
cells={k for m in where.values() for k in m}; pos=[c for c in courses if sg(c)=='+']
use=[(l,q) for (l,f),q in BOB.items() if all((c,l) in cells for c in q)]; par={c:c for c in courses}
for l,q in use:
    r={par[c] for c in q}; t=min(r); par={c:(t if p in r else p) for c,p in par.items()}
print('Mythical Beasts:',len(courses),'courses,',len(pos),'of one sign; pieces left by bobs among those',len({par[c] for c in pos}),'; and overall',len(set(par.values())))
