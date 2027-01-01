# back.py: turns a plan round, so that it is rung backwards from a lead end
import re,sys
def turn(t):
    g,l=t.split(' '); L=re.findall(r'([A-Z])([-s]?)',l); n=len(L); return g+' '+''.join(L[(-1-i)%n][0]+L[(-2-i)%n][1] for i in range(n))
if __name__=='__main__': print(turn(sys.argv[1]))
