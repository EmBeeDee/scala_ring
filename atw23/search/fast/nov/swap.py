# swap.py SECTION OUT LETTER=NOTATION...: a copy of the compositions file with some methods of one section changed, and its line for the repo's Show
import sys,re
sys.path.insert(0,'.'); from names import name; from pick import kind
n,o,*w=sys.argv[1:]; t=open('/tmp/atw23/compositions.md').read(); k=t.index('\n## %s.'%n); e=t.find('\n## %d.'%(int(n)+1)); e=len(t) if e<0 else e; q=t[k:e]; l=open('prove/%s/line.txt'%n).read()
for x in w:
    a,h=x.split('='); m=re.search(r'^\| %s \| (\w) \| (\S+) \| (\d+) \| \w+ \| [^|]*\|'%a,q,re.M); assert l.count(m[2])==1; l=l.replace(m[2],h); q=q.replace(m[0],'| %s | %s | %s | %s | %s | %s |'%(a,m[1],h,m[3],'Delight' if kind(h) else 'Surprise',(name(h,m[3]) or [('',)])[0][0]))
open(o+'.md','w').write(t[:k]+q+t[e:]); open(o+'.line','w').write(l)
