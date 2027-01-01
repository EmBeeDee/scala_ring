# ratings.py FILE [beasts]: writes the ratings into FILE: one table for all the compositions, and three columns and a line of totals for each one; safe to run again after a composition is added
import io, contextlib, os, re, sys
sys.path[:0] = ['.', 'cls', 'nov']
from rate import sections, methods, rate, peal_rows, MM
from detail import cnt, cl

COLS = ' Method music | Stiffness | False course heads |'
START, END = '### Ratings\n', '<!-- end of ratings -->\n'

def strip(text):
    """The file as it was without any ratings."""
    text = re.sub(re.escape(START) + '.*?' + re.escape(END) + '\n', '', text, flags=re.S)
    text = re.sub(r'\nTotals: method music [^\n]*\n', '', text)
    out = []; rated = False
    for l in text.split('\n'):
        if l.startswith('| | Group |'): rated = l.endswith(COLS)
        if rated and l.startswith('|'): l = '|'.join(l.split('|')[:-4]) + '|'
        elif not l.startswith('|'): rated = False
        out.append(l)
    return '\n'.join(out)

def write(text, beasts):
    text = strip(text); table = []
    for n, sec in sections(text):
        ms = methods(sec); R = {a: rate(*v) for a, v in ms.items()}; assert len(R) == 23, n
        c = cnt(rows := peal_rows(sec, ms)); head = sec.split('\n', 1)[0]
        t = [sum(r[k] for r in R.values()) for k in ('music', 'stiff', 'false')]
        title = head.split('. ', 1)[1].split(':')[0]; peal = re.search(r'\d+/\d+', head)[0]
        table.append('| %d | %s | %d | %s | %d | %d | %d | %d | %g | %d |' % (n, title, t[0], peal, c['5678'], c['8765'], c['4'], cl(rows), t[1], t[2]))
        lines = []; last = None
        for l in sec.split('\n'):
            m = re.match(r'\| ([A-Z]) \| \w \| ', l)
            if l.startswith('| | Group |'): l += COLS
            elif re.fullmatch(r'\|(---\|)+', l): l += '---|---|---|'
            elif m: l += ' %d | %g | %d |' % tuple(R[m[1]][k] for k in ('music', 'stiff', 'false')); last = len(lines)
            lines.append(l)
        lines[last] += '\n\nTotals: method music %d, stiffness %g, %d false course heads.' % tuple(t)
        text = text.replace(sec, '\n'.join(lines))
    b = [rate(*v) for v in beasts.values()]; assert len(b) == 23
    intro = START + '''
Method music adds up the runs and coursing sets in the first half lead of each method. Higher is better.

Stiffness is one for each place change over three in a row, and one for every four rows over 28 that a bell stays in the same two places. Falseness is the number of in-course false course heads, with 7 and 8 fixed, that the method has on its own; every peal here is true. Lower is better for both, and both are totals for the 23 methods.

5678s and 8765s are at the front or the back. The CompLib scores are estimates, and have been up to 17 away from the real ones.

| | Composition | Method music | Peal music | 5678s | 8765s | 4-bell runs | CompLib score | Stiffness | False course heads |
|---|---|---|---|---|---|---|---|---|---|
%s

For comparison, the 23 methods of Mythical Beasts have method music %d, stiffness %g and %d false course heads.

''' % ('\n'.join(table), *(sum(r[k] for r in b) for k in ('music', 'stiff', 'false'))) + END + '\n'
    return text.replace('## 1. ', intro + '## 1. ', 1)

if __name__ == '__main__':
    g = {}
    with contextlib.redirect_stdout(io.StringIO()): exec(open('night/structure.py').read(), g)
    p = sys.argv[1]; old = open(p).read(); new = write(old, g['sets']['Mythical Beasts'])
    assert strip(new) == strip(old) and write(new, g['sets']['Mythical Beasts']) == new
    open(p + '.new', 'w').write(new); os.replace(p + '.new', p); print('ratings written for', len(sections(new)), 'compositions')
