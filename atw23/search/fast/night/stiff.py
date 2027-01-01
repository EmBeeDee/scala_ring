# stiff.py: three rounds of short restarts on v003 which charge more for stiffness, leaving open the stiffest methods of the best all-Delight sets, and some of those of composition 30 which share its commonest second section
import sys
sys.argv = ['stiff.py']
src = open('/tmp/atw23/search/fast/night/delight2.py').read()
exec(src[:src.index('def round_(')])

LIVELY = (0.2, 0.45, 0.85, 0.8, 0.1, 0.3)

def lively(k, line):
    return value(LIVELY, k) - CHARGE * repeats(methods(line))

def stiffest(line, count):
    h = methods(line); i = sorted(range(23), key=lambda j: -globals()['line'](h[j], '12')[2])[:count]
    return 'x | ' + ' '.join('?' if j in i else x for j, x in enumerate(h)) + '\n'

def top(pattern, count=1):
    r = {l: (lively(k, l), k, repeats(methods(l)), l) for k, l in sets([pattern], START['v003'])}
    return sorted(r.values(), reverse=True)[:count]

a, b, c = top('v23/DM6-v003-0.out')[0][3], top('v23/DM7-v003-1.out')[0][3], open(FAST + '/nov/new30.line').read()
for n in range(1, 4):
    if n > 1:
        r = top('v23/DS*-v003-*.out', 400); a = r[0][3]; b = next((x[3] for x in r if len(set(methods(x[3])) & set(methods(a))) < 18), b)
        say('best', r[0][1], 'over five', r[0][2], 'score %.1f' % r[0][0])
    jobs = [('DS%d-v003-0' % n, stiffest(a, 3)), ('DS%d-v003-1' % n, stiffest(a, 6)), ('DS%d-v003-2' % n, stiffest(b, 4)), ('DS%d-v003-3' % n, opened(c, 6) if n < 3 else stiffest(b, 7))]
    with ThreadPoolExecutor(4) as pool: list(pool.map(lambda j: anneal(j[0], 'v003', 3000 + 10 * n + int(j[0][-1]), 150, LIVELY, j[1]), jobs))
for x in top('v23/DS*-v003-*.out', 3): say(x[1], 'over five', x[2], 'score %.1f' % x[0])
say('finished')
