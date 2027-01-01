# rate.py [FILE]: method music, stiffness and falseness of every method in every composition, checked against the totals the file states
import re, sys
sys.path[:0] = ['.', 'cls', 'nov']
from line import change, line, false_heads
from detail import cnt, cl
MM = {}
for l in open('rowmusic.txt'):
    a = l.split(); MM[tuple(map(int, a[0]))] = int(a[4])

def half_rows(half):
    rows = [tuple(range(1, 9))]
    for p in re.findall(r'-|x|\d+', half)[:15]: rows.append(tuple(rows[-1][i] for i in change(p)[0]))
    return rows

def sections(text):
    return [(int(m[1]), m[0]) for m in re.finditer(r'^## (\d+)\..*?(?=^## \d|\Z)', text, re.S | re.M)]

def methods(sec):
    return {m[1]: (m[2], m[3]) for m in re.finditer(r'^\| ([A-Z]) \| \w \| (\S+) \| (\d+) \|', sec, re.M)}

def rate(half, le):
    run, spell, stiff = line(half, le)
    return dict(music=sum(MM[r] for r in half_rows(half)), run=run, spell=spell, stiff=stiff, false=false_heads(half, le))

def peal_rows(sec, ms):
    """The peal rung from the calling in the file."""
    row = tuple(range(1, 9)); out = []
    calls = [m.groups() for l in re.search(r'```\n(.*?)```', sec, re.S)[1].splitlines() for m in re.finditer(r'([A-Z])([-s]?)', l.split(None, 1)[1].replace(' ', ''))]
    for a, c in calls:
        half, le = ms[a]; t = re.findall(r'-|\d+', half)
        for p in t + t[-2::-1] + [{'': le, '-': '14', 's': '1234'}[c]]: row = tuple(row[i] for i in change(p)[0]); out.append(row)
    assert row == tuple(range(1, 9)) and len(set(out)) == len(out) == 5152, (row, len(set(out)))
    return [''.join(map(str, r)) for r in out]

if __name__ == '__main__':
    text = open(sys.argv[1] if len(sys.argv) > 1 else '/tmp/atw23/compositions.md').read(); bad = 0
    for n, sec in sections(text):
        ms = methods(sec); R = {a: rate(*v) for a, v in ms.items()}; rows = peal_rows(sec, ms); c = cnt(rows)
        head = sec.split('\n', 1)[0]; stated = [int(x) for x in re.findall(r'\b\d{3}\b', head.split('. ', 1)[1].split(':', 1)[-1].split('/')[0])][0]; mine = sum(r['music'] for r in R.values())
        runs = re.search(r'Four-bell runs (\d+)|(\d+) 4-bell runs', sec); bad += stated != mine or len(ms) != 23
        print(n, len(ms), 'method music', mine, 'stated', stated, '' if stated == mine else 'DIFFERS', '| stiff %.2f false %d' % (sum(r['stiff'] for r in R.values()), sum(r['false'] for r in R.values())), '| est', cl(rows), '5678/8765/runs', c['5678'], c['8765'], c['4'], 'stated runs', next((x for x in runs.groups() if x), None) if runs else None, '|', re.search(r'(\d+/\d+)', head)[1])
    print(bad, 'compositions where the total differs')
