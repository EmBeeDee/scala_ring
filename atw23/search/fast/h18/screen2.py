# screen2.py SECS HOW_MANY_PLANS PER_START ARRANGEMENTS AT_ONCE SKIP DIR...: short method trials on several arrangements of the most musical of the plans named; SKIP arrangements of each are passed over
import os, re, subprocess, sys
from concurrent.futures import ThreadPoolExecutor

FAST = '/tmp/atw23/search/fast'
secs, plans, per_start, arrangements, at_once = map(int, sys.argv[1:6])
skip, names = int(sys.argv[6]), sys.argv[7:]
os.chdir(FAST)

def run(*a):
    return subprocess.run(a, capture_output=True, text=True).stdout

best = sorted(((float(open(f).readline().split()[0]), os.path.dirname(f)) for f in ['h18/%s/best.txt' % n for n in names]), reverse=True)[:plans]
print('plans', [(v, os.path.basename(d)) for v, d in best], flush=True)
jobs = []
for v, d in best:
    if not os.path.exists(d + '/open.txt'):
        run('python3', 'rank18.py', d, '9', '40')
        run('./open12', d, '60', '3')
    made = run('python3', 'mk18.py', d, str(arrangements), str(per_start)).splitlines()
    jobs += [(os.path.basename(d), l.split()[0], l.split()[1], l.split()[3]) for l in made if l.startswith('p')]
jobs = [j for j in jobs if int(j[1][1:]) >= skip]
jobs.sort(key=lambda j: int(j[1][1:]))
print(len(jobs), 'arrangements to try', flush=True)

def trial(job):
    d, p, value, start = job
    name = 'S-%s-%s' % (d, p)
    run('h18/try.sh', d, p, '7', str(secs), name)
    log = open('h18/%s.log' % name).read()
    done = re.search(r'complete sets (\d+)', log)
    clashes = re.findall(r'clashes ([\d ]+) swaps', log)
    got = []
    if os.path.exists('h18/%s.out' % name):
        got = [tuple(map(int, m)) for m in re.findall(r'^\d+s (\d+) \((\d+)/(\d+)\)', open('h18/%s.out' % name).read(), re.M)]
    top = max(got, key=lambda g: g[1]) if got else None
    return '%s %s holds %s start %s: complete %s, best %s, fewest clashes at the end %s' % (d, p, value, start, done.group(1) if done else log.strip().splitlines()[-1][:60], top, min(map(int, clashes[-1].split())) if clashes else '-')

with ThreadPoolExecutor(at_once) as pool:
    for line in pool.map(trial, jobs):
        print(line, flush=True)
