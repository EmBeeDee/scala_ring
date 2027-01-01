# mixed.py [test]: once the gently scored runs end, four 90-minute runs with gentle scoring on plans with mixed lead heads: two on composition 16's (14-4-4-1) and one on each 17-4-2 plan
import glob, re, subprocess, sys, time
from concurrent.futures import ThreadPoolExecutor

FAST = '/tmp/atw23/search/fast'
sys.path.insert(0, FAST + '/nov')
from line import line, false_heads

test = len(sys.argv) > 1
tag = 'test-' if test else ''
# name, plan, start, earlier results, least key runs to start from, and weights for method music, plain count, key runs, stiffness and false course heads
RUNS = [('M16a', 'c3/p2', 7, 'cl500/V2*.out', 0, (0.2, 0.5, 0.6, 0.3, 0.1)), ('M16b', 'c3/p2', 7, 'cl500/V2*.out', 228, (0.2, 0.3, 0.8, 0.3, 0.1)),
        ('M17a', 'c3/p0', 7, 'cl500/V0*.out', 0, (0.2, 0.5, 0.6, 0.3, 0.1)), ('M17b', 'v23/v078', 32, 'v23/T*-v078.out', 0, (0.2, 0.5, 0.6, 0.3, 0.1))]

def say(*a):
    print(time.strftime('%H:%M'), *a, flush=True)

def sets(pattern, start):
    """Every set found from this start: its figures, stiffness and false course heads, and its line."""
    for f in glob.glob(FAST + '/' + pattern):
        for l in open(f):
            m = re.match(r'(\d+)s (\d+) \((\d+)/(\d+)\) start (\d+) ', l)
            if m and l.endswith('\n') and int(m[5]) == start:
                h = l.split('|')[1].split(); assert len(h) == 23
                yield (int(m[2]), int(m[3]), int(m[4]), sum(line(x, '12')[2] for x in h), sum(false_heads(x, '12') for x in h)), l

def value(w, k):
    return w[0] * k[0] + w[1] * k[1] + w[2] * k[2] - w[3] * k[3] - w[4] * k[4]

def run(job):
    n, (name, plan, start, old, least, w) = job
    name = tag + name
    assert all(int(l.split()[1]) < 7 for l in open('%s/%s.plan' % (FAST, plan)) if l.strip())
    k, l = max((x for x in sets(old, start) if x[0][2] >= least), key=lambda x: value(w, x[0]))
    init = '%s/night/%s.init' % (FAST, name)
    open(init, 'w').write(l)
    args = ['nice', '-n', '5', 'caffeinate', '-i', '../atw10', 'plan=../%s.plan' % plan, 'start=%d' % start, 'seed=%d' % (740 + n), 'secs=%d' % (15 if test else 5400), 'out=%s.out' % name, 'init=' + init]
    args += ['%s=%s' % x for x in zip(('wm', 'wt', 'wr', 'ws', 'wf'), w)] + ['threads=%d' % (3 if test else 1)] + 'delight=1 maxpair=12 names=../named.txt wn=1 temps=12 pv1=0.8 pc1=6.5'.split()
    with open('%s/v23/%s.log' % (FAST, name), 'w') as log:
        code = subprocess.run(args, cwd=FAST + '/v23', stdout=log, stderr=log).returncode
    after = max(sets('v23/%s.out' % name, start), key=lambda x: value(w, x[0]), default=(None,))[0]
    say(name, plan, 'weights', w, '(method, plain, key, stiff, false) from', k, 'to', after, '' if code == 0 else 'EXIT %d' % code)

while not test and subprocess.run(['pgrep', '-f', 'night/gentle.p[y]'], capture_output=True).stdout:
    time.sleep(15)
say('start')
with ThreadPoolExecutor(2 if test else 4) as pool:
    list(pool.map(run, list(enumerate(RUNS))[1:3] if test else enumerate(RUNS)))
say('finished')
