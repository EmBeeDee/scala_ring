# three.py: how many Delight methods the search can choose from, letter by letter, in v068, and which methods of its best set are Surprise
import sys; sys.path[:0]=['.','nov']
from pick import kind
import re
L=max((l for l in open('night/top-v068.out')),key=lambda l:(lambda m:.2*int(m[1])+.45*int(m[2])+.85*int(m[3]))(re.search(r's (\d+) \((\d+)/(\d+)\)',l)))
print(L.split('|')[0]); h=L.split('|')[1].split(); od=open('v23/v068.txt').read().split()[0]
for i,x in enumerate(h): print(od[2*i:2*i+2],kind(x),x,'<- Surprise' if kind(x)==0 else '')
