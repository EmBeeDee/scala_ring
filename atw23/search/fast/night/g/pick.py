import pickle,sys
def L(f,cond,n,key):
    o=[o for o in pickle.load(open(f,'rb')) if cond(o)]; o.sort(key=key); print('==',f,len(o))
    for x in o[:n]: print('  ',*x[0],x[1],x[3],'big',x[5],x[6],'del',x[8],x[9],'stiff',x[13],'false',x[15])
m=lambda o:o[0][4]
k='night/g/choose-g24.pkl'
L(k,lambda o:m(o)>=905 and o[0][3]>=172 and o[0][1]>=29 and o[6]<=8,8,lambda o:(o[6],-sum(o[3]),o[13]))
L(k,lambda o:m(o)>=905 and o[0][3]>=172 and o[0][1]>=29,8,lambda o:(-sum(o[3]),o[13]))
L(k,lambda o:m(o)>=880,6,lambda o:(-o[0][3]-o[0][1]-o[0][2],o[13]))
L(k,lambda o:m(o)>=880 and o[0][3]>=172,6,lambda o:(-o[0][1],o[13]))
k='night/g/choose-g23.pkl'
L(k,lambda o:m(o)>=880,6,lambda o:(-o[0][3]-o[0][1]-o[0][2],o[13]))
L(k,lambda o:m(o)>=880,6,lambda o:(-sum(o[3]),o[13]))
L(k,lambda o:True,6,lambda o:(-o[0][3]-o[0][1]-o[0][2],o[13]))
L(k,lambda o:o[0][0]>=535,6,lambda o:(-sum(o[3]),o[13]))
