# delight2.py [test]: rounds of short restarts for 23-method sets with every method Delight, two runs on v003 (composition 30's plan) and two on v068, marking down each method over five which shares its second section
import random, sys
from collections import Counter

given = sys.argv[1:]; sys.argv = ['delight2.py']
src = open('/tmp/atw23/search/fast/night/five.py').read()
exec(src[:src.index('def best(')])
from pick import kind
from variety import secs

CHARGE, SAME = 3, 5
rng = random.Random(2027)

def methods(line):
    return line.split('|')[1].split()

def repeats(h):
    return sum(max(0, n - SAME) for n in Counter(secs(x)[1] for x in h).values())

def score(k, line):
    return value(MID, k) - CHARGE * repeats(methods(line))

def leaders(v):
    """The best set of each run on a version, best first and each one once."""
    r = {}
    for f in glob.glob('%s/v23/D[LM]*-%s-*.out' % (FAST, v)):
        k, l = max(sets(['v23/' + f.split('/')[-1]], START[v]), key=lambda x: score(*x), default=(None, None))
        if k: r[l.split('|')[1].strip()] = (score(k, l), k, repeats(methods(l)), l)
    return sorted(r.values(), reverse=True)

def opened(line, count):
    """The set with some methods left open, at least half of them from those which share the commonest second section."""
    h = methods(line); s = [secs(x)[1] for x in h]; top = Counter(s).most_common(1)[0][0]
    same = [i for i in range(23) if s[i] == top]; also = set(rng.sample(same, min(len(same), (count + 1) // 2)))
    also |= set(rng.sample([i for i in range(23) if i not in also], count - len(also)))
    return 'x | ' + ' '.join('?' if i in also else x for i, x in enumerate(h)) + '\n'

def anneal(name, v, seed, secs_, w, init):
    open('%s/night/%s.init' % (FAST, name), 'w').write(init)
    args = ['nice', '-n', '5', 'caffeinate', '-i', '../atw14', 'plan=%s.plan' % v, 'start=%d' % START[v], 'seed=%d' % seed, 'secs=%d' % secs_, 'out=%s.out' % name, 'init=%s/night/%s.init' % (FAST, name)]
    args += ['%s=%s' % x for x in zip(('wm', 'wt', 'wr', 'ws', 'wf', 'wd'), w)] + ('wv=%d same=%d delight=2 maxpair=12 names=../named.txt unnamed=1 threads=1 temps=12 pv1=0.8 pc1=6.5' % (CHARGE, SAME)).split()
    with open('%s/v23/%s.log' % (FAST, name), 'w') as log:
        code = subprocess.run(args, cwd=FAST + '/v23', stdout=log, stderr=log).returncode
    k, l = max(sets(['v23/%s.out' % name], START[v]), key=lambda x: score(*x), default=(None, None))
    if l: assert all(kind(x) in (1, 2) for x in methods(l)), name
    say('%-11s %2d open %s over five %d score %.1f' % (name, init.count('?'), k, repeats(methods(l)), score(k, l)) if k else name + ' no set', '' if code == 0 else 'EXIT %d' % code)

def round_(n, seconds, tag='DM'):
    jobs = []
    for a, v in enumerate(('v003', 'v068')):
        r = leaders(v); say('round %d, best of %s: %s over five %d score %.1f' % (n, v, r[0][1], r[0][2], r[0][0]))
        for b in (0, 1):
            line = r[0][3] if b == 0 else rng.choice(r[:5])[3]
            jobs.append(('%s%d-%s-%d' % (tag, n, v, b), v, 2000 + 10 * n + 2 * a + b, seconds, (MID, KEY, EVEN)[(n + b) % 3], opened(line, rng.choice((3, 4, 5, 6) if b == 0 else (6, 8, 10)))))
    with ThreadPoolExecutor(4) as pool: list(pool.map(lambda j: anneal(*j), jobs))

if given:
    round_(0, 15, 'test')
else:
    for n in range(1, 11): round_(n, 300)
    for v in ('v003', 'v068'):
        for x in leaders(v)[:3]: say('%s %s over five %d score %.1f' % (v, x[1], x[2], x[0]))
    say('finished')
