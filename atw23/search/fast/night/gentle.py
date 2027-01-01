# gentle.py [SCALE]: once the method music runs end, four 90-minute runs on the plans of compositions 23 and 24, with stiff lines and false methods gently marked down; SCALE shortens the runs for a test
import glob, os, re, subprocess, sys, time
from concurrent.futures import ThreadPoolExecutor

FAST = '/tmp/atw23/search/fast'
sys.path.insert(0, FAST + '/nov')
from line import line, false_heads

ATW = ['../atw10']
scale = float(sys.argv[1]) if len(sys.argv) > 1 else 1
tag = 'test-' if scale < 1 else ''
# name, folder, plan, start, earlier results, and weights for method music, plain count, key runs, stiffness and false course heads
RUNS = [('G24a', 'h18', 'g9y/p6', 23, 'h18/Y2-g9y-p6.out', (0.15, 0.5, 0.6, 0.3, 0.1)), ('G24b', 'h18', 'g9y/p6', 23, 'h18/Y2-g9y-p6.out', (0.15, 0.5, 0.6, 0.6, 0.2)),
        ('G23a', 'v23', 'v024', 7, 'v23/T70*-v024.out', (0.2, 0.5, 0.6, 0.3, 0.1)), ('G23b', 'v23', 'v024', 7, 'v23/T70*-v024.out', (0.2, 0.5, 0.6, 0.6, 0.2))]

def say(*a):
    print(time.strftime('%H:%M'), *a, flush=True)

def sets(pattern, folder, plan, start):
    """Every set found from this start: its figures, stiffness and false course heads, and its line."""
    ends = ['18' if int(l.split()[1]) > 6 else '12' for l in open('%s/%s/%s.plan' % (FAST, folder, plan)) if l.strip()]
    for f in glob.glob(FAST + '/' + pattern):
        for l in open(f):
            m = re.match(r'(\d+)s (\d+) \((\d+)/(\d+)\) start (\d+) ', l)
            if m and l.endswith('\n') and int(m[5]) == start:
                h = list(zip(l.split('|')[1].split(), ends)); assert len(h) == 23
                yield (int(m[2]), int(m[3]), int(m[4]), sum(line(*x)[2] for x in h), sum(false_heads(*x) for x in h)), l

def value(w, k):
    return w[0] * k[0] + w[1] * k[1] + w[2] * k[2] - w[3] * k[3] - w[4] * k[4]

def run(job):
    n, (name, folder, plan, start, old, w) = job
    name = tag + name
    k, l = max(sets(old, folder, plan, start), key=lambda x: value(w, x[0]))
    init = '%s/night/%s.init' % (FAST, name)
    open(init, 'w').write(l)
    args = ['nice', '-n', '5', 'caffeinate', '-i'] + ATW + ['plan=%s.plan' % plan, 'start=%d' % start, 'seed=%d' % (720 + n), 'secs=%d' % max(20, 5400 * scale), 'out=%s.out' % name, 'init=' + init]
    args += ['%s=%s' % x for x in zip(('wm', 'wt', 'wr', 'ws', 'wf'), w)] + 'delight=1 maxpair=12 names=../named.txt wn=1 threads=1 temps=12 pv1=0.8 pc1=6.5'.split()
    if folder == 'h18':
        args.append('no8=' + subprocess.run(['python3', 'follow.py', 'h18/%s.txt' % plan], cwd=FAST, capture_output=True, text=True, check=True).stdout.strip())
    with open('%s/%s/%s.log' % (FAST, folder, name), 'w') as log:
        code = subprocess.run(args, cwd='%s/%s' % (FAST, folder), stdout=log, stderr=log).returncode
    out = '%s/%s.out' % (folder, name)
    after = max(sets(out, folder, plan, start), key=lambda x: value(w, x[0]), default=(None,))[0]
    say(name, 'weights', w, '(method, plain, key, stiff, false) from', k, 'to', after, '' if code == 0 else 'EXIT %d' % code)

while scale == 1 and subprocess.run(['pgrep', '-f', 'night/better.p[y]'], capture_output=True).stdout:
    time.sleep(15)
say('start')
with ThreadPoolExecutor(4) as pool:
    list(pool.map(run, enumerate(RUNS)))
say('finished')
