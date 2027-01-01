# share.py PLAN: every way to share out the 161 leads of the plan's 23 whole courses between 23 methods with all the work, and every choice of lead head groups for each
import sys, time
from collections import Counter, defaultdict
H = tuple(int(x) - 1 for x in '13527486'); PL = [tuple(range(8))]
for _ in range(6): PL.append(tuple(PL[-1][i] for i in H))
def split(h):
    """The course of a lead head, written with 7 and 8 at home, and which of its seven leads this is."""
    h = [int(c) for c in h]
    for k, p in enumerate(PL):
        x = [0] * 8
        for i in range(8): x[p[i]] = h[i]
        if x[6:] == [7, 8]: return tuple(x), k
def lead(c, k): return tuple(c[i] for i in PL[k])
plan = [l.split() for l in open(sys.argv[1]) if l.strip()]
own = [frozenset(split(h) for h in m[2:]) for m in plan]; C = sorted({c for m in own for c, _ in m}); assert len(C) == 23
# a method takes one lead at each of the seven positions, and no bell may ring the same place bell twice
ways = []
def grow(k, got, used):
    if k == 7: ways.append(frozenset(got)); return
    for c in C:
        cells = {(b, p) for p, b in enumerate(lead(c, k)) if b > 1}
        if not cells & used: grow(k + 1, got + [(c, k)], used | cells)
t = time.time(); grow(0, [], frozenset()); at = defaultdict(list)
for w in ways:
    for x in w: at[x].append(w)
print(len(ways), 'ways for one method to get all its work on these courses; every method of the plan among them:', set(own) <= set(ways), flush=True)
covers = []
def cover(left, got):
    if not left: covers.append(got); return
    x = min(left, key=lambda x: sum(w <= left for w in at[x]))
    for w in at[x]:
        if w <= left: cover(left - w, got + [w])
cover(frozenset((c, k) for c in C for k in range(7)), [])
print(len(covers), 'ways to share out all 161 leads, %.0fs' % (time.time() - t), flush=True)
# with 2nds place lead ends the plain leads of each course must lead to seven different leads, or a lead end row comes twice
def groups(cv):
    """Every choice of lead head group for the 23 methods which keeps each course's lead ends different."""
    who = {x: i for i, w in enumerate(cv) for x in w}; out = []
    def go(i, o, taken):
        if i == 23: out.append(tuple(o)); return
        for g in range(1, 7):
            t = {(c, (k + g) % 7) for c, k in cv[i]}
            if not t & taken: go(i + 1, o + [g], taken | t)
    cv_order = []; left = set(range(23))
    while left:
        j = max(left, key=lambda j: sum(len({c for c, _ in cv[j]} & {c for c, _ in cv[i]}) for i in cv_order)); cv_order.append(j); left.remove(j)
    cv = [cv[j] for j in cv_order]; go(0, [], frozenset()); return out
T = Counter(); best = []
for cv in covers:
    G = groups(cv); T.update(tuple(sorted(Counter(g).values(), reverse=True)) for g in G); print('  one sharing:', len(G), 'choices of lead head groups', flush=True)
print('spreads possible:', sorted(T.items())); print('%.0fs' % (time.time() - t))
