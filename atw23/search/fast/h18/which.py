# which.py MDFILE SECTION...: the courses each written composition visits, told apart from the rows alone; the same number means the same set, rung forwards or backwards
import sys; sys.path[:0] = ['.', 'cls']
import builtins; o = builtins.open; md = sys.argv[1]
builtins.open = lambda p, *a, **k: o(md if str(p).endswith('compositions.md') else p, *a, **k)
import score
NEXT = '13527486'
def course(r):
    s = set()
    for _ in range(7): s.add(r); r = ''.join(r[int(x)-1] for x in NEXT)
    return min(s, key=lambda x: (x.index('7'), x)), s
def home(r):
    return [x for x in course(r)[1] if x[6:] == '78' or x[6:] == '87']
def key(rows):
    H = set()
    for r in rows:
        h = [x for x in home(r) if x.endswith('78')]
        H.add(h[0] if h else [x for x in home(r)][0].translate(str.maketrans('78', '87')))
    best = None
    for g in H:
        m = {ord(b): a for a, b in zip('12345678', g)}
        k = tuple(sorted(x.translate(m) for x in H))
        if best is None or k < best: best = k
    return len(H), best
seen = {}
for n in map(int, sys.argv[2:]):
    rows = [''.join(map(str, r)) for r in score.rows(score.call(n), score.meths(n))]
    f = [r for r in rows[::32]]; b = [r for r in rows[31::32]]
    if len({r[0] for r in f}) != 1: f = rows[31::32]; b = rows[30::32]
    (x, p), (y, q) = key(f), key([r.translate(str.maketrans('78', '87')) for r in b])
    k = min(p, q); print(n, 'courses', x, y, 'set', seen.setdefault(k, len(seen) + 1))
