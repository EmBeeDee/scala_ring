# structure.py: falseness, consecutive place changes and static lines of the methods in some peals, with standard methods for scale
import json, re
from collections import Counter
FAST = '/tmp/atw23/search/fast/'
src = open('/tmp/atw23/../src/main/scala/net/snowtiger/ringing/FCHCalculator.scala').read()
def table(name):
    body = src[src.index('val %s: Map' % name):]; body = body[:body.index('))\n\n') if '))\n\n' in body else len(body)]
    return {c: k for k, v in re.findall(r'"(\w+)" -> Set\(([^)]*)\)', body) for c in re.findall(r'\d{5}', v)}
POS, NEG = table('pos'), table('neg')
def change(p):
    s = set('' if p in '-x' else p); r = list(range(8)); i = 0
    if s and int(min(s)) % 2 == 0: s.add('1')
    if s and int(max(s)) % 2: s.add('8')
    while i < 8:
        if str(i + 1) in s: i += 1
        else: r[i], r[i + 1] = r[i + 1], r[i]; i += 2
    return tuple(r), frozenset(int(x) for x in s)
def lead(half, le):
    c = [change(p) for p in re.findall(r'-|x|\d+', half)]; assert len(c) == 16, half
    return c + c[-2::-1] + [change(le)]
def look(half, le):
    L = lead(half, le); rows = [tuple(range(1, 9))]
    for _ in range(7):
        for p, _s in L: rows.append(tuple(rows[-1][i] for i in p))
    assert rows[-1] == rows[0], half; rows = rows[:-1]
    true = len(set(rows)) == 224
    by = {}
    for r in rows: by.setdefault(r.index(1), []).append(r)
    F = set()
    for rs in by.values():
        for a in rs:
            for b in rs:
                m = dict(zip(a, b))
                if m[7] == 7 and m[8] == 8: F.add(''.join(str(m[k]) for k in range(2, 7)))
    F.discard('23456')
    groups = sorted({POS[f] for f in F if f in POS}) + sorted({NEG[f] + '-' for f in F if f in NEG})
    in_course = len([f for f in F if f in POS])
    nc = [bool(s) for _p, s in L]; twice = nc + nc; run = best = 0
    for x in twice: run = run + 1 if x else 0; best = max(best, run)
    pairs = sum(nc[i] and nc[i + 1] for i in range(15))
    # longest time any bell spends in two adjacent places, and how far lines hunt straight
    still = hunt = 0
    for bell in range(2, 9):
        line = [r.index(bell) for r in rows]; line += line[:64]
        i = 0
        for i in range(224):
            j = i; lo = hi = line[i]
            while j + 1 < len(line) and max(hi, line[j + 1]) - min(lo, line[j + 1]) <= 1: j += 1; lo = min(lo, line[j]); hi = max(hi, line[j])
            still = max(still, j - i + 1)
    blows = max(len(m[0]) for b in range(8) for m in re.finditer('1+', ''.join('1' if (b + 1) in s else '0' for _p, s in L * 2))) + 1
    return dict(true=true, groups=groups, incourse=in_course, run=best, pairs=pairs, still=still, blows=blows)
sets = {}
md = open('/tmp/atw23/compositions.md').read()
for n, name in ((16, 'Op. 9'), (21, 'Op. 14'), (23, 'Composition 23'), (24, 'Composition 24')):
    sec = re.search(r'^## %d\..*?(?=^## |\Z)' % n, md, re.S | re.M)[0]
    sets[name] = {m[0]: (m[1], m[2]) for m in re.findall(r'^\| ([A-W]) \| \w \| (\S+) \| (\d+) \|', sec, re.M)}
for i, name in ((10509, 'Mythical Beasts'),):
    d = json.load(open(FAST + 'night/complib/%d.json' % i))
    D = d['methodDefinitions']; D = D if isinstance(D, list) else json.loads(D)
    sets[name] = {m['mnemonic']: tuple(m['placeNotation'].split(',')) for m in D}
std = {}
for l in open(FAST + '../methodlib/S8', errors='replace'):
    f = l.rstrip().rsplit(' ', 2)
    if f[0] in ('Cambridge', 'Yorkshire', 'Bristol', 'London', 'Superlative', 'Rutland', 'Lincolnshire', 'Pudsey', 'Lessness', 'Cornwall'):
        std[f[0]] = (f[2][1:], '18' if f[1] > 'f' else '12')
print('standard'); 
for k, v in std.items():
    x = look(*v); print('  %-12s true %s FCH %s in-course false %d | longest run of place changes %d, pairs %d | longest in two places %d | blows %d' % (k, x['true'], ''.join(x['groups']) or 'none', x['incourse'], x['run'], x['pairs'], x['still'], x['blows']))
for name, ms in sets.items():
    X = {k: look(*v) for k, v in ms.items()}; n = len(X)
    print('\n%s: %d methods' % (name, n))
    print('  false in plain course:', [k for k, x in X.items() if not x['true']])
    print('  false groups per method, average %.1f; in-course false course heads, average %.1f; clean (no in-course): %s' % (sum(len(x['groups']) for x in X.values()) / n, sum(x['incourse'] for x in X.values()) / n, [k for k, x in X.items() if not x['incourse']]))
    print('  groups', ' '.join('%s:%s' % (k, ''.join(x['groups']) or 'none') for k, x in X.items())[:900])
    print('  longest run of place changes', sorted(Counter(x['run'] for x in X.values()).items()), 'pairs of them in a half lead, average %.1f' % (sum(x['pairs'] for x in X.values()) / n), {k: x['pairs'] for k, x in X.items() if x['pairs'] >= 6})
    print('  longest spell in two places', sorted(Counter(x['still'] for x in X.values()).items()), 'most blows in one place', max(x['blows'] for x in X.values()))
print()
for name, ms in sets.items():
    w = []
    for k, (h, le) in ms.items():
        L = lead(h, le); rows = [tuple(range(1, 9))]
        for _ in range(7):
            for p, _s in L: rows.append(tuple(rows[-1][i] for i in p))
        rows = rows[:-1]; top = (0, 0)
        for bell in range(2, 9):
            line = [r.index(bell) for r in rows] * 2
            for i in range(224):
                j = i; lo = hi = line[i]
                while j + 1 < 448 and max(hi, line[j + 1]) - min(lo, line[j + 1]) <= 1: j += 1; lo = min(lo, line[j]); hi = max(hi, line[j])
                top = max(top, (j - i + 1, lo + 1))
        w.append((top[0], '%d-%d' % (top[1], top[1] + 1), k))
    w.sort(reverse=True); print(name, 'average longest spell %.1f, over 32 rows: %d, worst' % (sum(x[0] for x in w) / len(w), sum(x[0] > 32 for x in w)), w[:5])
