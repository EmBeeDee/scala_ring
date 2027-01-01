"""Reads a CompLib grid with +n[..], ±n[old,new] and ±2|3[..] cells, nested or not, rings it part by part and compares it with a peal."""
import os,sys; HERE=os.path.dirname(os.path.abspath(__file__)); TOP=os.path.dirname(os.path.dirname(HERE)); sys.path[:0]=[HERE,os.path.join(TOP,'tools')]
import sys,re; from complib import PLACE,at; from prover import nxt,prove,R
def read(s,p,i=0,stop=''):
    """the text of s for part p, up to the first character in stop, and where it ended"""
    o=''
    while i<len(s) and s[i] not in stop:
        m=re.match(r'([+±])([\d|]+)\[',s[i:])
        if not m: o+=s[i]; i+=1; continue
        i+=m.end(); here=str(p) in m[2].split('|'); a,i=read(s,p,i,',]')
        if m[1]=='+': o+=a if here else ''
        else: b,i=read(s,p,i+1,']'); o+=b if here else a
        i+=1
    return o,i
def ring(tsv):
    L=[l.split('\t') for l in open(tsv).read().replace('+-','±').rstrip('\n').split('\n')]; cols=L[0][:-1]; h=R; out=[]; heads=[]; ms=''.join(r[-1] for r in L[1:])
    for p in (1,2,3):
        q=[(k,"'" if c=='s' else c) for r in L[1:] for k,x in zip(cols,r) for c in read(x,p)[0]]; o=''
        for m in read(ms,p)[0]:
            c=None
            if q and at(h,m,q[0][1])==PLACE[q[0][0]]: c=q.pop(0)[1]
            o+=m+(c or ''); h=nxt(h,m,c)
        assert not q,(p,q); out.append(o); heads.append(h)
    return out,heads
if __name__=='__main__':
    out,heads=ring(sys.argv[2]); want=[re.sub(r"[^BCESYLO'-]",'',p) for p in open(sys.argv[1]).read().split('|')[:3]]; print('same peal, part by part:',[a==b for a,b in zip(out,want)],heads); assert out==want
