# mkplans.py COUNT DIR...: for each two-18s plan, COUNT really different versions not tried before, from as many starting courses as possible, written to h18/DIRy
import os, re, subprocess, sys
want = int(sys.argv[1])
LET = 'abcdefghjklm'

def read(path):
    for line in open(path):
        f = line.split()
        yield line, f[0], f[1], ''.join(sorted(LET[int(x.split(':')[1]) - 1] for x in f[2:])), tuple(f[2:])

def tried(d):
    done = set()
    for n in os.listdir('h18'):
        m = re.fullmatch(r'S-%s-(p\d+)\.log' % d, n)
        if m:
            p = 'h18/%s/%s' % (d, m[1])
            done.add((open(p + '.start').read().strip(), ''.join(sorted(LET[int(l.split()[1]) - 1] for l in open(p + '.plan')))))
    return done

for d in sys.argv[2:]:
    done, seen, rounds, per = tried(d), set(), {}, {}
    for line, value, start, groups, _ in read('h18/%s/open.txt' % d):
        if (start, groups) in done or (value, groups) in seen:
            continue
        seen.add((value, groups))
        per[start] = per.get(start, 0) + 1
        rounds.setdefault(per[start], []).append(line)
    chosen = [l for r in sorted(rounds) for l in rounds[r]][:want]
    out = 'h18/%sy' % d
    os.makedirs(out)
    open(out + '/line.txt', 'w').write(open('h18/%s/line.txt' % d).read())
    open(out + '/open.txt', 'w').writelines(chosen)
    made = subprocess.run(['python3', 'mk18.py', out, str(want), str(want)], capture_output=True, text=True)
    lines = [l for l in made.stdout.splitlines() if l.startswith('p')]
    print(d, 'made', len(lines), 'skipped as tried', len(done), made.stderr[-300:])
    for l in lines:
        print('  ', l)
