import re
cl="""A -56-18.56-12.38-14-58.34-12.78,12 Delight
B -36-1458-58-36-12-58.16-12.78,12 Surprise
D 56-36.18.56-56.18.34-34.1258-14-18,12 Delight
E -56-14.56-12.38-12-18.34-12.78,12 Delight
F 56-56.14.56-56.38-14-1458-16-58,12 Surprise
G 56.34-14-56-38-34-18.34-36.18,12 Delight
H -36-14-58-18-12-18-34-58,12 Delight
I 38-34.16.58-58.16-34-18-36-78,12 Delight
J -58-14.56-12.38-34-58-16-18,12 Surprise
K 38-58.14.56-56.38-12-1458-16-58,12 Surprise
L 56-56.14-56-36-14-58.34-34.58,12 Surprise
M 38-58.14.58-12.38-12-18.36-16.78,12 Delight
W -58-14-58-16-12-1458-34-38,18 Surprise
N 36-36.14-56-16-14-18-56-78,12 Delight
O 38-58.14-56-16-14-1258-56-18,12 Surprise
P 38-36.14-56-18-14-58-56-78,12 Delight
Q 56-34.18.56.12-36.14-14.38.14-34.18,12 Delight
R 56-56.14.58-12.38.12-14.58.12-12.58,12 Surprise
S -36-14-56-38-14-58-34-58,12 Surprise
T -36-18-56-38-12-18.56-56.38,18 Delight
C 58-56.14-56-38-14-58-16-58,12 Surprise
U 56-56.18-12-38-34-38.12-34.18,12 Delight
V -36-14-58-18-12-1458-14-78,12 Delight"""
c={l.split()[0]:tuple(l.split()[1:]) for l in cl.splitlines()}
t=open('/tmp/atw23/compositions.md').read().split('\n## 26.')[1].split('\n## ')[0]
f={}
for l in t.splitlines():
    p=[x.strip() for x in l.split('|')]
    if re.match(r'\| [A-W] \|',l): f[p[1]]=(p[3]+','+p[4],p[5])
print(len(c),len(f),'same:',c==f,[k for k in f if c.get(k)!=f[k]])
b=re.search(r'```\n(.*?)```',t,re.S).group(1)
file=''.join(re.sub('[-s]','',l.split()[1]) for l in b.splitlines())
site="ONPM.GKLHJI.HJIGK.HJIG.PMQRON.WUTSV.K.GKLHJI.MQ.FACDBE.A.FAC.A.EFACDB.VWUTS.CDBEF.NPMQRO.DBE.VWUTS.CDBEF.R.LHJ.ONPMQR.H.TSVWU.MQRON.TSVWU.P.JIGKL.IGK.DB.VWUTS.WUTSV.EFAC.ONP.L.PMQRON.L.QR.GKLHJI.DBEFAC."
print('leads',len(file),'same order:',file==site.replace('.',''),'same calls:',[len(x) for x in site.split('.')[:-1]]==[len(l.split()[1])-1 for l in b.splitlines()])
