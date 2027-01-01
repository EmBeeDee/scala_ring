# delight.py [test]: 23-method sets with every method Delight, lead heads spread 14-4-4-1: trials on five versions with the Surprise methods of their best sets left open, then rounds of short restarts, three of each four runs on v068
import random, sys

given = sys.argv[1:]; sys.argv = ['delight.py']
src = open('/tmp/atw23/search/fast/night/five.py').read()
exec(src[:src.index('def anneal(')])
from pick import kind

# version: plan, start and the earlier results to begin from; op18 is the plan of Op. 9, 16 and 18
PLANS = {'v068': ('v068', 7, ['v23/F*-v068-*.out']), 'op18': ('../c3/p2', 7, ['nov/new29.line']), 'v053': ('v053', START['v053'], ['v23/F*-v053-*.out']),
         'v032': ('v032', START['v032'], ['v23/F*-v032-*.out']), 'v003': ('v003', START['v003'], ['v23/F1-v003-*.out'])}
rng = random.Random(23)

def methods(line):
    return line.split('|')[1].split()

def opened(line, count=0):
    """The set with its Surprise methods, and some others picked at random, left open."""
    h = methods(line); also = set(rng.sample(range(23), count))
    return 'x | ' + ' '.join('?' if kind(x) == 0 or i in also else x for i, x in enumerate(h)) + '\n'

def anneal(name, v, seed, secs, w, init):
    plan, start, _ = PLANS[v]
    args = ['nice', '-n', '5', 'caffeinate', '-i', '../atw13', 'plan=%s.plan' % plan, 'start=%d' % start, 'seed=%d' % seed, 'secs=%d' % secs, 'out=%s.out' % name]
    if init:
        open('%s/night/%s.init' % (FAST, name), 'w').write(init); args.append('init=%s/night/%s.init' % (FAST, name))
    args += ['%s=%s' % x for x in zip(('wm', 'wt', 'wr', 'ws', 'wf', 'wd'), w)] + 'delight=2 maxpair=12 names=../named.txt unnamed=1 threads=1 temps=12 pv1=0.8 pc1=6.5'.split()
    with open('%s/v23/%s.log' % (FAST, name), 'w') as log:
        code = subprocess.run(args, cwd=FAST + '/v23', stdout=log, stderr=log).returncode
    k, l = best(['v23/%s.out' % name], start, MID)
    if l: assert all(kind(x) in (1, 2) for x in methods(l)), name
    say('%-10s %s %s value %.1f' % (name, v, k, value(MID, k)) if k else name + ' no set', '' if code == 0 else 'EXIT %d' % code)

def together(jobs):
    with ThreadPoolExecutor(4) as pool: list(pool.map(lambda j: anneal(*j), jobs))

def leaders(v, pattern='DL*'):
    """The best set of each finished run on a version, best first."""
    r = []
    for f in glob.glob('%s/v23/%s-%s-*.out' % (FAST, pattern, v)):
        k, l = best(['v23/' + f.split('/')[-1]], PLANS[v][1], MID)
        if k: r.append((value(MID, k), k, l))
    return sorted(r, reverse=True)

def first(v):
    return best(PLANS[v][2], PLANS[v][1], MID)[1]

if given:
    for v in PLANS: print(v, opened(first(v)).split('|')[1].count('?'), 'open')
    together([('test-a', 'v068', 1, 25, MID, opened(first('v068'))), ('test-b', 'op18', 2, 25, MID, opened(first('op18')))])
else:
    say('trials')
    together([('DL0-v068-0', 'v068', 1100, 360, MID, opened(first('v068'))), ('DL0-v068-1', 'v068', 1101, 360, KEY, opened(first('v068'))), ('DL0-op18-0', 'op18', 1102, 360, MID, opened(first('op18'))),
              ('DL0-v053-0', 'v053', 1103, 360, MID, opened(first('v053'))), ('DL0-v068-2', 'v068', 1104, 360, MID, None), ('DL0-op18-1', 'op18', 1105, 360, MID, None),
              ('DL0-v032-0', 'v032', 1106, 360, MID, opened(first('v032'))), ('DL0-v003-0', 'v003', 1107, 360, MID, opened(first('v003')))])
    for n in range(1, 9):
        rest = max((v for v in PLANS if v != 'v068'), key=lambda v: max([x[0] for x in leaders(v)], default=-1))
        a, b = leaders('v068'), leaders(rest)
        for v, r in (('v068', a), (rest, b)):
            if r: say('round %d, best of %s: %s value %.1f' % (n, v, r[0][1], r[0][0]))
        pick = lambda: rng.choice(a[:4])[2]
        jobs = [('DL%d-v068-0' % n, 'v068', 1100 + 10 * n, 330, (MID, KEY, EVEN)[n % 3], opened(a[0][2])), ('DL%d-v068-1' % n, 'v068', 1101 + 10 * n, 330, (KEY, MID)[n % 2], opened(pick(), 5)), ('DL%d-v068-2' % n, 'v068', 1102 + 10 * n, 330, MID, opened(pick(), 9))]
        if b: jobs.append(('DL%d-%s-3' % (n, rest), rest, 1103 + 10 * n, 330, (MID, KEY)[n % 2], opened(b[0][2], 4 * (n % 2))))
        together(jobs)
    for v in PLANS:
        for x in leaders(v)[:2]: say('%s %s value %.1f' % (v, x[1], x[0]))
    say('finished')
