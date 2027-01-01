# line.py: how stiff a method is: one for each place change over three running, and one for each four rows over 28 that a bell stays in two adjacent places; and how false it is in its own plain course
import re
from functools import lru_cache
def change(p):
    s = set('' if p in '-x' else p); r = list(range(8)); i = 0
    if s and int(min(s)) % 2 == 0: s.add('1')
    if s and int(max(s)) % 2: s.add('8')
    while i < 8:
        if str(i + 1) in s: i += 1
        else: r[i], r[i + 1] = r[i + 1], r[i]; i += 2
    return tuple(r), bool(s)
@lru_cache(None)
def line(half, le):
    """The most place changes running, the longest spell in two places, and the stiffness."""
    c = [change(p) for p in re.findall(r'-|x|\d+', half)]; assert len(c) == 16, half
    L = c + c[-2::-1] + [change(le)]; run = most = 0
    for _p, x in L * 2: run = run + 1 if x else 0; most = max(most, run)
    most = min(most, 32); rows = [tuple(range(8))]
    for _ in range(14):
        for p, _x in L: rows.append(tuple(rows[-1][i] for i in p))
    path = [r.index(1) for r in rows[:-1]]; spell = 0
    for k in range(7):
        n = 0
        for p in path: n = n + 1 if p in (k, k + 1) else 0; spell = max(spell, n)
    spell = min(spell, 224)
    return most, spell, max(0, most - 3) + max(0, spell - 28) / 4
@lru_cache(None)
def false_heads(half, le):
    """How many in-course course heads, with 7 and 8 fixed, are false against the plain course."""
    c = [change(p) for p in re.findall(r'-|x|\d+', half)]; L = c + c[-2::-1] + [change(le)]; rows = [tuple(range(1, 9))]
    for _ in range(7):
        for p, _x in L: rows.append(tuple(rows[-1][i] for i in p))
    cell = {}
    for r in rows[:-1]: cell.setdefault((r.index(1), r.index(7), r.index(8)), []).append(r)
    F = set()
    for v in cell.values():
        for a in v:
            for b in v: m = dict(zip(a, b)); F.add(tuple(m[k] for k in range(2, 7)))
    return sum(sum(f[i] > f[j] for i in range(5) for j in range(i + 1, 5)) % 2 == 0 for f in F) - 1
