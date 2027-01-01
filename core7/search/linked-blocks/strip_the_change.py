import os,sys; HERE=os.path.dirname(os.path.abspath(__file__)); TOP=os.path.dirname(os.path.dirname(HERE)); sys.path[:0]=[HERE,os.path.join(TOP,'tools')]
import re,sys
"""Turns peals with one more change into the block without it, in the form the search reads."""
SEVEN=re.compile(r"(?<=(..)')([A-Z]{7})'(?=([A-Z]))")
def strip(z):
    ps=[p.strip() for p in z.split('|') if p.strip()]; place=set.intersection(*({(m[1],m[3]) for m in SEVEN.finditer(p)} for p in ps))
    if len(place)!=1: return None
    place=place.pop(); mark=lambda m:f"{{{m[2]}}}'" if (m[1],m[3])==place else f"\0{m[2]}\1"
    ps=[re.sub(r"'\x00(.*?)\x01",r"['\1']",SEVEN.sub(mark,p)) for p in ps]
    k=[i for i,p in enumerate(ps) if '(' in p]
    if len(k)!=1: return None
    k=k[0]; q=next((p for i,p in enumerate(ps) if i!=k and '[' not in p),None)
    if q is None: return None
    pre,post=ps[k][:ps[k].index('(')],ps[k][ps[k].index(')')+1:]; bare=lambda p:re.sub(r"\['.*?'\]",'',re.sub(r'\{.*?\}','{}',p)); head,tail,whole=bare(pre),bare(post),bare(q)
    if not whole.endswith(tail) or not whole.startswith(head): return None
    ps[k]=pre+whole[len(head):len(whole)-len(tail)]+post; return ' | '.join(ps)+' |'
if __name__=='__main__':
    w=[strip(l.split(' : ')[-1].strip()) for l in open(sys.argv[1])]; w=list(dict.fromkeys(x for x in w if x)); open(sys.argv[2],'w').write('\n'.join(w)+'\n'); print(len(w)); print(w[0])
