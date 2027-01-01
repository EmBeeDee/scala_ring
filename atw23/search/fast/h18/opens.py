# opens.py PLAN...: rank many arrangements of each plan folder in h18, then keep those where every method can have an opening true against the others
import subprocess, sys
from concurrent.futures import ThreadPoolExecutor

FAST = '/tmp/atw23/search/fast'

def one(name):
    d = 'h18/' + name
    ranked = subprocess.run(['python3', 'rank18.py', d, '9', '40'], cwd=FAST, capture_output=True, text=True)
    kept = subprocess.run(['nice', '-n', '5', './open12', d, '60', '3'], cwd=FAST, capture_output=True, text=True)
    lines = open(FAST + '/' + d + '/open.txt').read().splitlines()
    out = ['== ' + name, (ranked.stdout + ranked.stderr).strip().splitlines()[-1]]
    out += [l[:420] for l in (kept.stdout + kept.stderr).strip().splitlines()[-2:]]
    out.append('best kept: ' + ' '.join('%s@%s' % tuple(l.split()[:2]) for l in lines[:6]))
    return '\n'.join(out)

with ThreadPoolExecutor(3) as pool:
    for text in pool.map(one, sys.argv[1:]):
        print(text, flush=True)
