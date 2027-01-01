# look.py ID...: how each composition shares out its courses, leads and methods
import json, re, sys
from collections import Counter, defaultdict
PB = '13527486'
def course(r):
    out = []
    for _ in range(7):
        out.append(r); r = ''.join(r[int(x) - 1] for x in PB)
    return frozenset(out)
for i in sys.argv[1:]:
    d, j = json.load(open(i + '.json')), json.load(open(i + '-rows.json'))
    rows = [x[0] if isinstance(x, list) else x['row'] for x in j['rows']]
    rows = [r for r in rows if re.fullmatch('[1-8]{8}', r)]
    assert rows[0] == rows[1] == '12345678' == rows[-1]; rows = rows[1:-1]; L = len(rows) // 32
    if i == sys.argv[1]: print('sample', j['rows'][:2], len(rows), list(j))
    heads = [rows[32 * k] for k in range(L)]
    m = re.sub(r'[#()]', ' ', d['methodCalling']).split()
    defs = d['methodDefinitions']
    print('\n', i, d['title'], d['composerDetails'][0]['name'], 'rows', len(rows), 'different', len(set(rows[:32 * L])), 'leads', L, 'named', len(m), 'different lead heads', len(set(heads)))
    if len(m) != L: print('methods listed', len(m)); continue
    cs = [course(h) for h in heads]; names = {c: n for n, c in enumerate(dict.fromkeys(cs))}
    per = Counter(names[c] for c in cs); print(' courses', len(names), 'leads in each', sorted(Counter(per.values()).items(), reverse=True))
    own = defaultdict(set)
    for a, c in zip(m, cs): own[a].add(names[c])
    print(' courses each method visits', Counter(len(v) for v in own.values()))
    groups = defaultdict(list)
    for a, v in own.items(): groups[frozenset(v)].append(a)
    print(' sets of courses shared', [(len(k), ''.join(sorted(v)) if all(len(x) == 1 for x in v) else v) for k, v in groups.items()][:30])
    # methods joined when they share any course
    left = set(own); comps = []
    while left:
        g = {left.pop()}
        while True:
            more = {b for b in left if any(own[b] & own[a] for a in g)}
            if not more: break
            g |= more; left -= more
        comps.append((len(g), len(set().union(*(own[a] for a in g)))))
    print(' separate groups (methods, courses)', sorted(comps, reverse=True))
    runs = [len(x[0]) for x in re.finditer(r'(.)\1*', ''.join(chr(65 + sorted(own).index(a)) for a in m))]
    calls = Counter(re.sub(r'[^–sxbdp]', '', d['calling']))
    print(' changes of method', sum(a != b for a, b in zip(m, m[1:])), 'longest run', max(runs), 'calling', d['calling'][:160])
    ends = [rows[32 * k + 31] for k in range(L)]
    bob = sum(1 for k in range(L - 1) if [x for x in range(8) if ends[k][x] == heads[k + 1][x]] == [0, 3]); single = sum(1 for k in range(L - 1) if [x for x in range(8) if ends[k][x] == heads[k + 1][x]] == [0, 1, 2, 3])
    print(' bobs', bob, 'singles', single, 'lead ends by places', Counter(''.join(str(x + 1) for x in range(8) if ends[k][x] == heads[k + 1][x]) for k in range(L - 1)))
    fixed = all(h[6:] in ('78', '87') or True for h in heads)
    tt = sum(any(x[6:] == '78' for x in c) or any(x[6:] == '87' for x in c) for c in set(cs)); print(' courses with 7 and 8 together', tt, 'of', len(names))
    b = Counter(r[4:] for r in rows); four = 0
    run = {''.join(map(str, range(k, k + 4))) for k in range(1, 6)}; run |= {x[::-1] for x in run}
    print(' 5678/8765 back', b['5678'], b['8765'], '4-bell runs', sum((r[:4] in run) + (r[4:] in run) for r in rows))
