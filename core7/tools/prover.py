import itertools,time,re
PN={'B':("-58-14.58-58.36.14-14.58-14-18","18"),'O':("-56-14-56-38-14-58-14-58","18"),'E':("-38-14-56-16-12-58-14-58","12"),
'S':("-36-14-58-36-14-58-36-78","12"),'Y':("-38-14-58-16-12-38-14-78","12"),'L':("38-38.14-12-38.14-14.58.16-16.58","12"),'C':("-38-14-1258-36-14-58-16-78","12")}
def pn(s):
    o=[]
    for p in re.findall(r'-|\d+',s):
        o.append(set() if p=='-' else {int(c) for c in p})
    return o
def app(r,p):
    r=list(r); i=1
    while i<=8:
        if i in p: i+=1
        else: r[i-1],r[i]=r[i],r[i-1]; i+=2
    return ''.join(r)
R='12345678'
M={}
for k,(h,le) in PN.items():
    h=pn(h); body=h+h[-2::-1]; assert len(body)==31,(k,len(body))
    rows=[R]
    for p in body: rows.append(app(rows[-1],p))
    M[k]=(rows,{int(c) for c in le}); assert len(rows)==32
def tr(x,r): return ''.join(x[int(c)-1] for c in r)
def leadrows(lh,m): return [tr(lh,r) for r in M[m][0]]
def nxt(lh,m,call=None):
    e=tr(lh,M[m][0][-1]); return app(e,{None:M[m][1],'-':{1,4},"'":{1,2,3,4}}[call])
def prove(s,parts):
    s=re.sub(r'\s','',s); lh=R; rows=[]; atw=set(); ld=[]
    for _ in range(parts):
        i=0
        while i<len(s):
            m=s[i]; c=s[i+1] if i+1<len(s) and s[i+1] in "-'" else None; i+=2 if c else 1
            ld.append((lh,m,c)); rows+=leadrows(lh,m)
            for b in range(2,9): atw.add((m,b,lh.index(str(b))+1))
            lh=nxt(lh,m,c)
    return lh,len(rows),len(rows)-len(set(rows)),atw,ld,set(rows)
C={
'5-spliced 5088 (B C O S Y)':("BS-CYS SCY-BBBBBB B' O-OC'CO- CSSCSCS- SCSY'CSC O'OBBBB-YYY YYY'OOO OOOO'",3),
'5-spliced 4992 (B C O S Y)':("BS-CSY SCY-BBBBBB B' O-OC'CO- CSSCSCS- SCSY'CSC O'OBBO-YYY YYY'OOO OOOO'",3),
'6-spliced 5088 by David B Wilson (no London)':("E-Y'E- CCCCCCC- O-BBBBBB B' O-SE- OOOOOOO-E EEEEEE'SSS' SSS-SE- YYYYYYY' BS'E",3),
'7-spliced 5760 exact, noted as 5952 in PPE3Part.scala':("SL-SSESY-SESY-LLC-CCCY- YO-OBBOO-E CYCS-SYC- O-EC- ELY- LOLOL- CCS-EOBEE E-EY- E-S-YYS-",3),
'7-spliced 5472 exact':("SYSY-B-E L-EEC-OOBL- OBLLO-L CL-OBOBE-O- L-ELLOE- B- YCESC- E-SSSY YSY-CCCY- E-C-SYS-",3),
'7-spliced 5152 inexact':("BB-OBBO'CCC- ESL- SCY-SE' SSC-OOBO- CO-YEYSC'B OS' E-YCY'LLLEELL'S- YESSY' OOBL'B BB-OBBO'CCC- ESL- SCY-SE' SSC-OOBO- CO-YEYSC'B OS' E-YCY'EEELLEE'S- YESSY' OOBL'B BB-OBBO'CCC- ESL- SCY-SE' SSC-OOBO- CO-YEYSC'B OS' E-YCYS- YESSY' OOBL'B",1)}
if __name__=='__main__':
    for n,(s,p) in C.items():
        lh,l,f,a,ld,_=prove(s,p); k=len({m for m,_,_ in a}); print(f'{n}: ends {lh} len {l} repeats {f} atw {len(a)}/{49*k} calls',sum(1 for x in ld if x[2]))
        if k==7 and len(a)>320:
            miss={}
            for m in PN:
                for b in range(2,9):
                    q=[p for p in range(2,9) if (m,b,p) not in a]
                    if q: miss.setdefault(m,[]).append(f'{b}:{"".join(map(str,q))}')
            print('   missing',miss)
