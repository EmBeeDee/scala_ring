# op14.py [test]: once the mixed lead head runs end, four 90-minute runs on composition 21's plan (Op. 14) with gentle scoring, dull methods marked down and no library methods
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
PLAN, START = 'a4/p0', 22
ENDS = ['18' if int(l.split()[1]) > 6 else '12' for l in open('%s/h18/%s.plan' % (FAST, PLAN)) if l.strip()]
OLD = ['h18/L-a4-p0.out', 'h18/L-a4-p0b.out', 'h18/N-op14.out', 'h18/S-a4-p0.out']
# name, whether it starts from the best earlier set, and weights for method music, plain count, key runs, stiffness, false course heads and dullness
RUNS = [('O14a', True, (0.2, 0.5, 0.6, 0.3, 0.1, 0.3)), ('O14b', True, (0.2, 0.35, 0.9, 0.3, 0.1, 0.3)),
        ('O14c', True, (0.35, 0.5, 0.8, 0.3, 0.1, 0.5)), ('O14d', False, (0.2, 0.5, 0.6, 0.3, 0.1, 0.3))]

def say(*a):
    print(time.strftime('%H:%M'), *a, flush=True)

def sets(files):
    """Every set without library methods: its figures with stiffness, false course heads and dullness, and its line."""
    for f in files:
        for l in open(FAST + '/' + f):
            m = re.match(r'(\d+)s (\d+) \((\d+)/(\d+)\) start (\d+) ', l)
            if m and l.endswith('\n') and int(m[5]) == START:
                h = list(zip(l.split('|')[1].split(), ENDS)); assert len(h) == 23
                if any(library(*x) for x in h): continue
                own = [sum(mm[r] for r in lead(x[0])[:16]) for x in h]; assert sum(own) == int(m[2]), (sum(own), l)
                yield (int(m[2]), int(m[3]), int(m[4]), sum(line(*x)[2] for x in h), sum(false_heads(*x) for x in h), sum(max(0, 25 - x) for x in own)), l

def value(w, k):
    return w[0] * k[0] + w[1] * k[1] + w[2] * k[2] - w[3] * k[3] - w[4] * k[4] - w[5] * k[5]

def run(job):
    n, (name, warm, w) = job
    name = tag + name
    args = ['nice', '-n', '5', 'caffeinate', '-i', '../atw12', 'plan=%s.plan' % PLAN, 'start=%d' % START, 'seed=%d' % (760 + n), 'secs=%d' % (15 if test else 5400), 'out=%s.out' % name]
    k = None
    if warm:
        k, l = max(earlier, key=lambda x: value(w, x[0]))
        init = '%s/night/%s.init' % (FAST, name)
        open(init, 'w').write(l)
        args.append('init=' + init)
    args += ['%s=%s' % x for x in zip(('wm', 'wt', 'wr', 'ws', 'wf', 'wd'), w)] + 'delight=1 maxpair=12 names=../named.txt unnamed=1 threads=1 temps=12 pv1=0.8 pc1=6.5'.split()
    args.append('no8=' + subprocess.run(['python3', 'follow.py', 'h18/%s.txt' % PLAN], cwd=FAST, capture_output=True, text=True, check=True).stdout.strip())
    with open('%s/h18/%s.log' % (FAST, name), 'w') as log:
        code = subprocess.run(args, cwd=FAST + '/h18', stdout=log, stderr=log).returncode
    after = max(sets(['h18/%s.out' % name]), key=lambda x: value(w, x[0]), default=(None,))[0]
    say(name, 'weights', w, '(method, plain, key, stiff, false, dull) from', k, 'to', after, '' if code == 0 else 'EXIT %d' % code)

earlier = list(sets(OLD))
say(len(earlier), 'earlier sets without library methods')
while not test and subprocess.run(['pgrep', '-f', 'night/mixed.p[y]'], capture_output=True).stdout:
    time.sleep(15)
say('start')
with ThreadPoolExecutor(2 if test else 4) as pool:
    list(pool.map(run, list(enumerate(RUNS))[:2] if test else enumerate(RUNS)))
say('finished')
