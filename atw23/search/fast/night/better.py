# better.py [SCALE]: once the two-18s runs end, four 90-minute runs on v024 favouring method music, from different sets and weights; SCALE shortens the runs for a test
import os, re, subprocess, sys, time
from concurrent.futures import ThreadPoolExecutor

FAST = '/tmp/atw23/search/fast'
ATW8 = ['../atw8']
scale = float(sys.argv[1]) if len(sys.argv) > 1 else 1
tag = 'test-' if scale < 1 else ''
# name, weights for method music, plain count and key runs, and the set (method, plain, key) to start from
RUNS = [('a', (0.2, 0.5, 0.6), (792, 474, 235)), ('b', (0.3, 0.5, 0.6), (806, 466, 231)),
        ('c', (0.2, 0.5, 0.6), (851, 447, 216)), ('d', (0.2, 0.3, 0.8), (792, 474, 235))]

def say(*a):
    print(time.strftime('%H:%M'), *a, flush=True)

def sets(path):
    for line in open(path) if os.path.exists(path) else []:
        m = re.match(r'(\d+)s (\d+) \((\d+)/(\d+)\)', line)
        if m and line.endswith('\n'):
            yield tuple(map(int, m.groups()))[1:], line

known = {k: l for f in ('T701-v024', 'T702-v024') for k, l in sets('%s/keep/%s.out' % (FAST, f))}

def run(job):
    n, (letter, (wm, wt, wr), start) = job
    name = '%sT703%s-v024' % (tag, letter)
    init = '%s/night/%s.init' % (FAST, name)
    open(init, 'w').write(known[start])
    args = ['nice', '-n', '5', 'caffeinate', '-i'] + ATW8 + ['plan=v024.plan', 'start=7', 'seed=%d' % (710 + n), 'secs=%d' % max(20, 5400 * scale), 'out=%s.out' % name,
            'init=' + init, 'wm=%s' % wm, 'wt=%s' % wt, 'wr=%s' % wr] + 'delight=1 maxpair=12 names=../named.txt wn=1 threads=1 temps=12 pv1=0.8 pc1=6.5'.split()
    with open('%s/v23/%s.log' % (FAST, name), 'w') as log:
        code = subprocess.run(args, cwd=FAST + '/v23', stdout=log, stderr=log).returncode
    best = max((wm * k[0] + wt * k[1] + wr * k[2], k) for k, _ in sets('%s/v23/%s.out' % (FAST, name))) if os.path.exists('%s/v23/%s.out' % (FAST, name)) else (0, None)
    say(name, 'weights', wm, wt, wr, 'from', start, 'best (method, plain, key)', best[1], '' if code == 0 else 'EXIT %d' % code)

while scale == 1 and subprocess.run(['pgrep', '-f', 'night.py plan[s]'], capture_output=True).stdout:
    time.sleep(15)
say('start')
with ThreadPoolExecutor(4) as pool:
    list(pool.map(run, enumerate(RUNS)))
say('finished')
