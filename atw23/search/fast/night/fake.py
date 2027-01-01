# fake.py: stands in for atw8 in a test of night.py: checks the files it is given, and writes results in the same form
import os, random, sys, time
a = dict(x.split('=', 1) for x in sys.argv[1:]); assert os.path.exists(a['plan']) and os.path.exists('rowmusic.txt') and os.path.exists(a['names']) and a['start'].isdigit()
if 'init' in a: print('init', open(a['init']).read()[:40].strip())
time.sleep(1); r = random.Random(a['plan'] + a['seed'])
if r.random() > .2: open(a['out'], 'w').write(''.join('%ds %d (%d/%d) start %s delight 9 named 0 |h h h\n' % (t, r.randint(700, 880), r.randint(380, 460), r.randint(180, 230), a['start']) for t in (3, 5)))
print('args', sorted(a))
