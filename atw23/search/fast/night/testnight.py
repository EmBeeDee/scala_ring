# night.py sets|methods|plans [SCALE]: short method trials of many versions, then 90-minute runs on the best four, never more than four at once; SCALE shortens every run for a test
import os, re, subprocess, sys, time
from concurrent.futures import ThreadPoolExecutor

FAST = '/tmp/atw23/search/fast'
part, scale = sys.argv[1], float(sys.argv[2]) if len(sys.argv) > 2 else 1
tag = 'test-' if scale < 1 else ''
COMMON = 'delight=1 maxpair=12 names=../named.txt wn=1 threads=1 temps=12 pv1=0.8 pc1=6.5 wm=0.1 wt=0.5 wr=0.6'.split()

def say(*a):
    print(time.strftime('%H:%M'), *a, flush=True)

def results(out):
    rows = []
    if os.path.exists(out):
        for line in open(out):
            m = re.match(r'(\d+)s (\d+) \((\d+)/(\d+)\)', line)
            if m and line.endswith('\n'):
                t, method, plain, key = map(int, m.groups())
                rows.append((0.1 * method + 0.5 * plain + 0.6 * key, plain, key, method, t, line))
    return rows

def best(out, within=10 ** 9):
    rows = [r for r in results(out) if r[4] <= within]
    return max(rows) if rows else (0, 0, 0, 0, 0, '')

def run(job):
    folder, plan, name, seed, secs, init = job
    args = ['nice', '-n', '5', 'caffeinate', '-i', 'python3', '../night/fake.py', 'plan=%s.plan' % plan, 'start=' + open('%s/%s/%s.start' % (FAST, folder, plan)).read().strip(),
            'seed=%d' % seed, 'secs=%d' % max(20, secs * scale), 'out=%s.out' % name] + COMMON
    if folder == 'h18':
        no8 = subprocess.run(['python3', 'follow.py', 'h18/%s.txt' % plan], cwd=FAST, capture_output=True, text=True).stdout.strip()
        assert no8, plan
        args.append('no8=' + no8)
    if init:
        start = '%s/night/%s.init' % (FAST, name)
        open(start, 'w').write(init)
        args.append('init=' + start)
    with open('%s/%s/%s.log' % (FAST, folder, name), 'w') as log:
        code = subprocess.run(args, cwd='%s/%s' % (FAST, folder), stdout=log, stderr=log).returncode
    b = best('%s/%s/%s.out' % (FAST, folder, name))
    say(name, 'value %.1f plain %d key %d method %d at %ds' % b[:5], '' if code == 0 else 'EXIT %d' % code)
    return b

def together(jobs):
    with ThreadPoolExecutor(4) as pool:
        return list(pool.map(run, jobs))

AFTER = {'sets': 'atw8 plan=.* seed=701 secs=5400', 'methods': 'night.py set[s]', 'plans': 'night.py method[s]'}
while scale == 1 and subprocess.run(['pgrep', '-f', AFTER[part]], capture_output=True).stdout:
    time.sleep(15)
say('start', part)
if part == 'sets':
    plans = [n for n in range(60) if n not in (0, 3, 4)]
    if scale < 1:
        plans = plans[:5]
    found = together([('h18', 'n9x/p%d' % n, tag + 'X1-p%d' % n, 801, 220, '') for n in plans])
    top = sorted(zip(found, plans), reverse=True)[:4]
    say('best four', [(n, '%.1f' % b[0]) for b, n in top])
    together([('h18', 'n9x/p%d' % n, tag + 'X2-p%d' % n, 802, 5400, b[5]) for b, n in top])
elif part == 'plans':
    names = ['%sy/p%d' % (d, n) for n in range(10) for d in 'd9 j13 a1 g3 m12 n12 c8 j14 c5 b6 g9 i10'.split()]
    if scale < 1:
        names = names[:5]
    found = together([('h18', p, tag + 'Y1-' + p.replace('/', '-'), 901, 220, '') for p in names])
    top = sorted(zip(found, names), reverse=True)[:4]
    say('best four', [(p, '%.1f' % b[0]) for b, p in top])
    together([('h18', p, tag + 'Y2-' + p.replace('/', '-'), 902, 5400, b[5]) for b, p in top])
else:
    first = {l.split()[0]: best('%s/v23/T601-%s.out' % (FAST, l.split()[0])) for l in open(FAST + '/v23/versions.txt')}
    had_long = {'v002', 'v003', 'v005', 'v021', 'v024', 'v028', 'v045'}
    names = sorted((v for v in first if v not in had_long), key=lambda v: -first[v][0])[:16]
    if scale < 1:
        names = names[:5]
    say('second tries', names)
    found = together([('v23', v, tag + 'T602-' + v, 602, 600, '') for v in names])
    top = [(max(b, first[v]), v) for b, v in zip(found, names)]
    top = sorted(top, reverse=True)[:2]
    again = [(best('%s/v23/T701-%s.out' % (FAST, v)), v) for v in ('v021', 'v024')]
    say('best', [(v, '%.1f' % b[0]) for b, v in top], 'and again', [(v, '%.1f' % b[0]) for b, v in again])
    together([('v23', v, tag + 'T702-' + v, 702, 5400, b[5]) for b, v in top + again])
say('finished', part)
