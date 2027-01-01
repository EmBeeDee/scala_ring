# n16.py [test]: once the Op. 14 runs end, four 90-minute runs on 23-method plans with lead heads spread 14-4-4-1, with gentle scoring, dull methods marked down and no library methods
import glob, re, subprocess, sys, time
from concurrent.futures import ThreadPoolExecutor

FAST = '/tmp/atw23/search/fast'
sys.path.insert(0, FAST + '/nov')
sys.path.insert(0, FAST)
from line import line, false_heads
from names import name as library
from pick import lead, mm

test = len(sys.argv) > 1
tag = 'test-' if test else ''
# name, plan, start, earlier results (None: the most musical set of the mixed runs, with its two library methods left open), and weights for method music, plain count, key runs, stiffness, false course heads and dullness
RUNS = [('N16a', 'c3/p2', 7, ['cl500/V2*.out', 'v23/M16*.out'], (0.2, 0.5, 0.6, 0.3, 0.1, 0.3)), ('N16b', 'c3/p2', 7, None, (0.2, 0.5, 0.6, 0.3, 0.1, 0.3)),
        ('N16c', 'v23/v028', 39, ['v23/T*-v028.out'], (0.2, 0.5, 0.6, 0.3, 0.1, 0.3)), ('N16d', 'c3/p1', 7, ['cl500/V1*.out', 'v23/T*-v003.out'], (0.2, 0.5, 0.6, 0.3, 0.1, 0.3))]

def say(*a):
    print(time.strftime('%H:%M'), *a, flush=True)

def sets(patterns, start):
    """Every set without library methods: its figures with stiffness, false course heads and dullness, and its line."""
    for f in sorted(f for p in patterns for f in glob.glob(FAST + '/' + p)):
        for l in open(f):
            m = re.match(r'(\d+)s (\d+) \((\d+)/(\d+)\) start (\d+) ', l)
            if m and l.endswith('\n') and int(m[5]) == start:
                h = [(x, '12') for x in l.split('|')[1].split()]; assert len(h) == 23
                if any(library(*x) for x in h): continue
                own = [sum(mm[r] for r in lead(x[0])[:16]) for x in h]; assert sum(own) == int(m[2]), (sum(own), l)
                yield (int(m[2]), int(m[3]), int(m[4]), sum(line(*x)[2] for x in h), sum(false_heads(*x) for x in h), sum(max(0, 25 - x) for x in own)), l

def value(w, k):
    return w[0] * k[0] + w[1] * k[1] + w[2] * k[2] - w[3] * k[3] - w[4] * k[4] - w[5] * k[5]

def run(job):
    n, (name, plan, start, old, w) = job
    name = tag + name
    assert all(int(l.split()[1]) < 7 for l in open('%s/%s.plan' % (FAST, plan)) if l.strip())
    k, init = None, FAST + '/night/open943.init'
    if old:
        k, l = max(sets(old, start), key=lambda x: value(w, x[0]))
        init = '%s/night/%s.init' % (FAST, name)
        open(init, 'w').write(l)
    args = ['nice', '-n', '5', 'caffeinate', '-i', '../atw13', 'plan=../%s.plan' % plan, 'start=%d' % start, 'seed=%d' % (780 + n), 'secs=%d' % (25 if test else 5400), 'out=%s.out' % name, 'init=' + init]
    args += ['%s=%s' % x for x in zip(('wm', 'wt', 'wr', 'ws', 'wf', 'wd'), w)] + 'delight=1 maxpair=12 names=../named.txt unnamed=1 threads=1 temps=12 pv1=0.8 pc1=6.5'.split()
    with open('%s/v23/%s.log' % (FAST, name), 'w') as log:
        code = subprocess.run(args, cwd=FAST + '/v23', stdout=log, stderr=log).returncode
    after = max(sets(['v23/%s.out' % name], start), key=lambda x: value(w, x[0]), default=(None,))[0]
    say(name, plan, 'weights', w, '(method, plain, key, stiff, false, dull) from', k, 'to', after, '' if code == 0 else 'EXIT %d' % code)

while not test and subprocess.run(['pgrep', '-f', 'night/op14.p[y]'], capture_output=True).stdout:
    time.sleep(15)
say('start')
with ThreadPoolExecutor(4) as pool:
    list(pool.map(run, list(enumerate(RUNS))[1:2] if test else enumerate(RUNS)))
say('finished')
