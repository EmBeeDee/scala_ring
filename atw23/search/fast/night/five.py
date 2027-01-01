# five.py [test]: the little-searched versions of the 23-method plan with lead heads spread 14-4-4-1: short trials of each against the two well-searched ones, then long runs on the best three, then restarts from the best sets
import re, subprocess, sys, time
from concurrent.futures import ThreadPoolExecutor

src = open('/tmp/atw23/search/fast/night/n16.py').read()
argv, sys.argv = sys.argv, ['five.py']
exec(src[:src.index('def run(job)')])
test = len(argv) > 1

# weights for method music, plain count, key runs, stiffness, false course heads and dullness: even ones, ones that favour key runs, and the yardstick between them
EVEN, KEY, MID = (0.2, 0.5, 0.6, 0.3, 0.1, 0.3), (0.15, 0.4, 1.1, 0.3, 0.1, 0.3), (0.2, 0.45, 0.85, 0.3, 0.1, 0.3)
FIVE, KNOWN = ['v032', 'v053', 'v058', 'v061', 'v068'], ['v003', 'v028']
START = {v: int(open('%s/v23/%s.start' % (FAST, v)).read()) for v in FIVE + KNOWN}

def best(patterns, start, w):
    return max(sets(patterns, start), key=lambda x: value(w, x[0]), default=(None, None))

def anneal(name, v, seed, secs, w, init=None):
    """One run; init is the line of an earlier set to start from."""
    args = ['nice', '-n', '5', 'caffeinate', '-i', '../atw13', 'plan=%s.plan' % v, 'start=%d' % START[v], 'seed=%d' % seed, 'secs=%d' % secs, 'out=%s.out' % name]
    if init:
        open('%s/night/%s.init' % (FAST, name), 'w').write(init)
        args.append('init=%s/night/%s.init' % (FAST, name))
    args += ['%s=%s' % x for x in zip(('wm', 'wt', 'wr', 'ws', 'wf', 'wd'), w)] + 'delight=1 maxpair=12 names=../named.txt unnamed=1 threads=1 temps=12 pv1=0.8 pc1=6.5'.split()
    with open('%s/v23/%s.log' % (FAST, name), 'w') as log:
        code = subprocess.run(args, cwd=FAST + '/v23', stdout=log, stderr=log).returncode
    k = best(['v23/%s.out' % name], START[v], MID)[0]
    say(name, v, 'even' if w == EVEN else 'key', 'from a set' if init else 'from nothing', '->', k, 'value %.1f' % value(MID, k) if k else '', '' if code == 0 else 'EXIT %d' % code)

def trials(secs):
    jobs = []
    for n, v in enumerate(FIVE + KNOWN):
        old = best(['v23/T*-%s.out' % v], START[v], MID)[1]
        for m, (w, init) in enumerate([(EVEN, None), (KEY, None)] + ([(EVEN, old), (KEY, old)] if v in FIVE else [])):
            jobs.append(('F1-%s-%d' % (v, m), v, 800 + 10 * n + m, secs, w, init))
    return jobs

def ranking(stage, versions):
    r = []
    for v in versions:
        k, l = best(['v23/%s-%s-*.out' % (stage, v)], START[v], MID)
        if k: r.append((value(MID, k), v, k, l))
    return sorted(r, reverse=True)

def longs(r, secs):
    (_, a, _, la), (_, b, _, lb), (_, c, _, lc) = r[:3]
    return [('F2-%s-0' % a, a, 901, secs, EVEN, la), ('F2-%s-1' % a, a, 902, secs, KEY, la), ('F2-%s-0' % b, b, 903, secs, MID, lb), ('F2-%s-0' % c, c, 904, secs, MID, lc)]

def restarts(r, secs):
    a, b = r[0], r[1]
    return [('F3-%s-%d' % (a[1], n), a[1], 950 + n, secs, w, a[3]) for n, w in enumerate((EVEN, KEY, MID))] + [('F3-%s-9' % b[1], b[1], 959, secs, MID, b[3])]

def together(jobs):
    with ThreadPoolExecutor(4) as pool:
        list(pool.map(lambda j: anneal(*j), jobs))

if test:
    for j in trials(480): print(j[:5], (j[5] or '')[:40])
    old = []
    for v in FIVE:
        k, l = best(['v23/T*-%s.out' % v], START[v], MID); old.append((value(MID, k), v, k, l))
    for j in longs(sorted(old, reverse=True), 5400) + restarts(sorted(old, reverse=True), 1800): print(j[:5], j[5][:40])
    together([('test-a', 'v032', 1, 75, EVEN, None), ('test-b', 'v053', 2, 75, KEY, old[1][3])])
else:
    say('trials'); together(trials(480))
    for x in ranking('F1', FIVE + KNOWN): say('%.1f' % x[0], x[1], x[2])
    say('long runs'); together(longs(ranking('F1', FIVE), 5400))
    for x in ranking('F2', FIVE): say('%.1f' % x[0], x[1], x[2])
    say('restarts'); together(restarts(ranking('F2', FIVE), 1500))
    for x in ranking('F3', FIVE): say('%.1f' % x[0], x[1], x[2])
    say('finished')
