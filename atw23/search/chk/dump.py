import struct,sys
def u(b,o): n=struct.unpack_from('>H',b,o)[0]; return b[o+2:o+2+n].decode(),o+2+n
b=open(sys.argv[1],'rb').read(); o=0; n=struct.unpack_from('>i',b,o)[0]; o=4; names=[]
for _ in range(n): x,o=u(b,o); names.append(x)
for _ in range(n): x,o=u(b,o)
P=dict(zip('0.0 0.1 0.2 0.3 0.4 0.6 1.0 1.1 1.3 1.4 1.5 1.6 2.0 2.1 2.3 2.5 2.6 3.0 3.1 3.2 3.4 3.5 3.6'.split(),'BDKUNEORZWYFAVMPSCGHILT'))
L=P if '0.1' in names else {str(i)+'.0':chr(65+i) for i in range(23)}
f=open(sys.argv[2],'w'); t=0
for k in range(n):
    m=struct.unpack_from('>i',b,o)[0]; o+=4
    for _ in range(m):
        o+=4+231*4+4+46+46+23; p,o=u(b,o); _,o=u(b,o); _,o=u(b,o)
        for q in p.split(','): f.write(L[names[k]]+' '+q+'\n'); t+=1
print(names,t)
