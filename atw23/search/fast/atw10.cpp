// Fills a one-part plan with methods by heat-bath annealing. Plan file: one line for each method: letter order(1-6) and seven lead heads.
#include <vector>
#include <array>
#include <map>
#include <unordered_map>
#include <string>
#include <fstream>
#include <sstream>
#include <iostream>
#include <cstdio>
#include <cstdint>
#include <cstring>
#include <cmath>
#include <algorithm>
#include <thread>
#include <mutex>
#include <chrono>
#include <random>
#include <numeric>
#include <set>
#include <atomic>
#include <functional>
using namespace std; typedef uint64_t U; typedef array<uint8_t,8> Row;
static double now(){ static auto t0=chrono::steady_clock::now(); return chrono::duration<double>(chrono::steady_clock::now()-t0).count(); }
struct Pn{ string s; uint8_t mask; array<uint8_t,8> from; bool x; int lo,hi; };
static Pn mk(const string&s){ Pn p; p.s=s; p.mask=0; p.x=s=="-"; p.lo=9;p.hi=0; if(!p.x) for(char c:s){int k=c-'1';p.mask|=1<<k;p.lo=min(p.lo,k);p.hi=max(p.hi,k);} int i=0; while(i<8){ if(p.mask>>i&1){p.from[i]=i;i++;} else {p.from[i]=i+1;p.from[i+1]=i;i+=2;} } return p; }
static inline Row ap(const Row&r,const Pn&p){ Row o; for(int i=0;i<8;i++) o[i]=r[p.from[i]]; return o; }
static int F7[8]={5040,720,120,24,6,2,1,1};
static int rankOf(const Row&r){ int n=0; unsigned used=0; for(int i=0;i<8;i++){ int b=r[i]; int less=b-__builtin_popcount(used&((1u<<b)-1)); n+=less*F7[i]; used|=1u<<b; } return n; }
static uint8_t mTot[40320],mR[40320],mQ[40320],mM[40320]; static uint16_t inSec[40320]; static uint8_t secOf[40320];
static Row parseRow(const string&s){ Row r; for(int i=0;i<8;i++) r[i]=s[i]-'1'; return r; }
static vector<vector<Pn>> lists; static vector<Pn> HL; static Pn P12,P18;
struct Opt{ array<uint8_t,16> pn; uint16_t s[4]; uint8_t start; int mm; array<int,9> marks; uint8_t nm=0; uint8_t delight, pairs, maxpair; float stiff=0; uint8_t fch=0; };
static U hashS(const string&s){ U h=1469598103934665603ULL; for(char c:s){h^=(uint8_t)c;h*=1099511628211ULL;} return h^(h>>29); }
static unordered_map<string,char> named; static double wN=0;
struct Letter{ vector<array<U,9>> hs; char name; int order; vector<Row> lh,le; vector<Opt> o; vector<array<uint16_t,56>> sl[4]; };
static vector<Letter> L; static int N; static int allowDelight=0,maxPair=24,minPairs=1; static vector<Row> starts; static int S0;
static int startId(int a,int b){ return a*8+b; }
static unordered_map<U,int> lineIds;
static bool okPair(int pos,const Pn&a,const Pn&last){ // a rung at change pos (1-15) after last
  if((a.x&&last.x)||(a.mask&last.mask)) return false; bool cross=a.x||last.x;
  if(pos==2||pos==3) return cross||a.lo>last.hi||a.hi<last.lo; if(pos==10||pos==11) return cross; if(pos==14||pos==15) return cross; return true; }
// Note: changes 13-14 and 14-15 need a cross in each pair, and change 13 only has to share no place with change 12
static float stiffness(const Row*r,const Pn*const*c,const Pn&le){ // one for each place change over three running, and one for each four rows over 28 in two adjacent places
  int run=0,top=0; for(int i=0;i<64;i++){ const Pn&p=i%32==31?le:*c[i%32]; run=p.x?0:run+1; top=max(top,min(run,32)); }
  Row last=ap(r[31],le); int len[7]={0},most=0; int b=1; for(int l=0;l<14;l++){ for(int i=0;i<32;i++){ int p=0; while(r[i][p]!=b) p++; for(int k=0;k<7;k++){ if(p==k||p==k+1) most=max(most,++len[k]); else len[k]=0; } } int q=0; while(last[q]!=b) q++; b=q; }
  return max(0,top-3)+max(0,min(most,224)-28)/4.0f; }
static int falseness(const Row*r,const Pn&le){ // in-course course heads, with 7 and 8 fixed, which are false against the method's own plain course
  static thread_local vector<Row> cell[512]; for(auto&x:cell) x.clear(); Row h; for(int i=0;i<8;i++) h[i]=i; Row step=ap(r[31],le);
  for(int l=0;l<7;l++){ for(int i=0;i<32;i++){ Row x; int a=0,b=0,c=0; for(int p=0;p<8;p++){ x[p]=h[r[i][p]]; if(x[p]==0)a=p; if(x[p]==6)b=p; if(x[p]==7)c=p; } cell[a*64+b*8+c].push_back(x); } Row n; for(int p=0;p<8;p++) n[p]=h[step[p]]; h=n; }
  set<int> f; for(auto&v:cell) for(auto&x:v) for(auto&y:v){ int m[8]; for(int p=0;p<8;p++) m[x[p]]=y[p]; int inv=0,code=0; for(int i=1;i<6;i++){ code=code*8+m[i]; for(int j=i+1;j<6;j++) inv+=m[i]>m[j]; } if(inv%2==0) f.insert(code); }
  return (int)f.size()-1; }
static string no8; // methods which always follow an 8ths place lead end, so may not open with an 8ths place
static void enumerateLetter(Letter&l,vector<vector<array<uint16_t,224>>>&){
  vector<array<uint8_t,16>> found; struct St{ Row a[14]; }; vector<St> st(16); for(int i=0;i<7;i++){st[0].a[i]=l.lh[i];st[0].a[7+i]=l.le[i];}
  vector<uint8_t> seen(40320,0); int rk[16][14]; for(int i=0;i<14;i++){rk[0][i]=rankOf(st[0].a[i]); seen[rk[0][i]]=1;}
  array<uint8_t,16> ch{}; map<array<uint16_t,56>,int> ids[4]; Row rounds; for(int i=0;i<8;i++)rounds[i]=i;
  auto leaf=[&](int h){ ch[15]=h; // blue lines, front work and music from rounds
    const Pn*c[31]; for(int i=0;i<15;i++){c[i]=&lists[i][ch[i]];c[30-i]=c[i];} c[15]=&HL[h]; int d=0; for(int i:{3,7,11}) d+=c[i]->s=="18"; if(d==3||(d&&!allowDelight)) return; if(allowDelight==2&&!d) return;
    Row r[32]; r[0]=rounds; for(int i=0;i<31;i++) r[i+1]=ap(r[i],*c[i]); map<int,int> pr; int mx=0; for(int i=0;i<32;i++) if(r[i][0]!=0&&r[i][1]!=0){ int a=min(r[i][0],r[i][1]),b=max(r[i][0],r[i][1]); mx=max(mx,++pr[a*8+b]); }
    if(mx>maxPair||(int)pr.size()<minPairs) return; array<U,9> hh; hh[8]=0; Opt o; o.pn=ch; o.delight=d; o.pairs=pr.size(); o.maxpair=mx; o.start=startId(ch[0],ch[1]); o.stiff=stiffness(r,c,l.order>6?P18:P12); o.fch=falseness(r,l.order>6?P18:P12); o.mm=0; for(int i=0;i<16;i++) o.mm+=mM[rankOf(r[i])];
    int pl[8]; for(int b=1;b<8;b++){ string s; for(int i=0;i<32;i++){ int p=0; while(r[i][p]!=b)p++; s+=char('0'+p);} hh[b-1]=hashS(s); } (void)pl;
    string ab="A"+to_string(l.order); static const int tr[10]={0,1,0,1,2,3,2,3,4,5}; for(int i=0;i<10;i++){ for(int k=0;k<8;k++) if((c[i]->mask>>k&1)&&k>tr[i]) ab+=char('0'+k); ab+=','; } hh[7]=hashS(ab); if(!named.empty()){ string q=l.order>6?"8 ":""; for(int i=0;i<16;i++){ const Pn&p=i<15?lists[i][ch[i]]:HL[ch[15]]; q+=p.s; q+=' '; } auto it=named.find(q); if(it!=named.end()){ o.nm=it->second; hh[8]=hashS(string("name ")+it->second); } } l.hs.push_back(hh);
    for(int k=0;k<4;k++){ array<uint16_t,56> s; int n=0; for(int i=4*k;i<4*k+4;i++) for(int j=0;j<14;j++) s[n++]=inSec[rk[i][j]]; sort(s.begin(),s.end()); auto it=ids[k].emplace(s,(int)ids[k].size()); if(it.second) l.sl[k].push_back(s); o.s[k]=it.first->second; } l.o.push_back(o); };
  function<void(int)> go=[&](int p){ // p changes done
    if(p==15){ for(int h=0;h<(int)HL.size();h++){ if(HL[h].mask&lists[14][ch[14]].mask) continue; if(ap(st[15].a[0],HL[h])==st[15].a[7]) leaf(h);} return; }
    const Pn&last=p?lists[p-1][ch[p-1]]:l.order>6?P18:P12; for(int k=0;k<(int)lists[p].size();k++){ const Pn&a=lists[p][k]; if(!okPair(p+1,a,last)) continue; if(!p&&(a.mask>>7&1)&&no8.find(l.name)!=string::npos) continue; bool ok=true; int j=0; for(;j<14;j++){ st[p+1].a[j]=ap(st[p].a[j],a); int q=rankOf(st[p+1].a[j]); rk[p+1][j]=q; if(seen[q]){ok=false;break;} seen[q]=1; } if(ok){ ch[p]=k; go(p+1); } while(--j>=0) seen[rk[p+1][j]]=0; } };
  go(0); }
static void prune(){ // drops any section which clashes with every option for some other letter, until nothing changes
  for(int round=0;round<20;round++){ size_t before=0,after=0; for(auto&l:L) before+=l.o.size();
    for(int k=0;k<4;k++){ vector<vector<U>> by(N); vector<int> W(N); vector<vector<uint8_t>> live(N); for(int i=0;i<N;i++){ int n=L[i].sl[k].size(); live[i].assign(n,0); for(auto&o:L[i].o) live[i][o.s[k]]=1; W[i]=(n+63)/64; by[i].assign((size_t)10080*W[i],0); for(int s=0;s<n;s++) if(live[i][s]) for(int r:L[i].sl[k][s]) by[i][(size_t)r*W[i]+s/64]|=1ULL<<(s&63); }
      vector<vector<uint8_t>> dead(N); vector<thread> th; atomic<int> nx{0}; for(int t=0;t<3;t++) th.emplace_back([&]{ int i; while((i=nx++)<N){ dead[i].assign(live[i].size(),0); vector<U> hit; for(int s=0;s<(int)live[i].size();s++) if(live[i][s]) for(int j=0;j<N&&!dead[i][s];j++) if(j!=i){ hit.assign(W[j],0); for(int r:L[i].sl[k][s]){ U*b=&by[j][(size_t)r*W[j]]; for(int w=0;w<W[j];w++) hit[w]|=b[w]; } bool any=false; for(int t2=0;t2<(int)live[j].size()&&!any;t2++) if(live[j][t2]&&!(hit[t2/64]>>(t2&63)&1)) any=true; if(!any) dead[i][s]=1; } } }); for(auto&t:th)t.join();
      for(int i=0;i<N;i++) L[i].o.erase(remove_if(L[i].o.begin(),L[i].o.end(),[&](const Opt&o){return dead[i][o.s[k]];}),L[i].o.end()); }
    for(auto&l:L) after+=l.o.size(); if(after==before) break; }
  for(auto&l:L) for(int k=0;k<4;k++){ vector<int> m(l.sl[k].size(),-1); vector<array<uint16_t,56>> ns; for(auto&o:l.o){ int&x=m[o.s[k]]; if(x<0){x=ns.size();ns.push_back(l.sl[k][o.s[k]]);} o.s[k]=x; } l.sl[k]=ns; } }
// music of every option from every start
static vector<vector<int16_t>> val; static vector<vector<uint8_t>> tot,r56; static double wM=0.1,wT=1,wR=1,wS=0,wF=0;
static void music(){ tot.resize(N); r56.resize(N); int R=starts.size(); vector<vector<uint8_t>> pT(R),pR(R); vector<Row> all(40320); { Row r; for(int i=0;i<8;i++)r[i]=i; do all[rankOf(r)]=r; while(next_permutation(r.begin(),r.end())); }
  for(int s=0;s<R;s++){ Row inv; for(int i=0;i<8;i++) inv[starts[s][i]]=i; pT[s].resize(40320); pR[s].resize(40320); for(int q=0;q<40320;q++){ Row t; for(int i=0;i<8;i++) t[i]=inv[all[q][i]]; int z=rankOf(t); pT[s][q]=mTot[z]; pR[s][q]=mR[z]; } }
  vector<vector<int>> full(4,vector<int>(10080)); for(int q=0;q<40320;q++) full[secOf[q]][inSec[q]]=q;
  for(int i=0;i<N;i++){ int n=L[i].o.size(); tot[i].assign((size_t)n*R,0); r56[i].assign((size_t)n*R,0); vector<vector<uint8_t>> a(4),b(4); for(int k=0;k<4;k++){ int m=L[i].sl[k].size(); a[k].assign((size_t)m*R,0); b[k].assign((size_t)m*R,0); for(int s=0;s<m;s++) for(int r:L[i].sl[k][s]) for(int x=0;x<R;x++){ a[k][(size_t)s*R+x]+=pT[x][full[k][r]]; b[k][(size_t)s*R+x]+=pR[x][full[k][r]]; } }
    for(int o=0;o<n;o++) for(int x=0;x<R;x++) for(int k=0;k<4;k++){ tot[i][(size_t)o*R+x]+=a[k][(size_t)L[i].o[o].s[k]*R+x]; r56[i][(size_t)o*R+x]+=b[k][(size_t)L[i].o[o].s[k]*R+x]; } } }
struct Inv{ vector<int> at; vector<int> v; vector<int> own; }; static Inv inv[4],linv; static vector<int> base[4]; static vector<int> obase; 
static void index(){ for(int k=0;k<4;k++){ base[k].assign(N+1,0); for(int i=0;i<N;i++) base[k][i+1]=base[k][i]+L[i].sl[k].size(); inv[k].at.assign(10081,0); for(auto&l:L) for(auto&s:l.sl[k]) for(int r:s) inv[k].at[r+1]++; partial_sum(inv[k].at.begin(),inv[k].at.end(),inv[k].at.begin()); inv[k].v.resize(inv[k].at.back()); auto p=inv[k].at; for(int i=0;i<N;i++) for(int s=0;s<(int)L[i].sl[k].size();s++) for(int r:L[i].sl[k][s]) inv[k].v[p[r]++]=base[k][i]+s; inv[k].own.assign((size_t)10080*(N+1),0); for(int r=0;r<10080;r++){ int q=inv[k].at[r]; for(int i=0;i<=N;i++){ while(q<inv[k].at[r+1]&&inv[k].v[q]<base[k][i]) q++; inv[k].own[(size_t)r*(N+1)+i]=q; } } }
  obase.assign(N+1,0); for(int i=0;i<N;i++) obase[i+1]=obase[i]+L[i].o.size(); int M=lineIds.size(); linv.at.assign(M+1,0); for(auto&l:L) for(auto&o:l.o) for(int m:o.marks) if(m>=0) linv.at[m+1]++; partial_sum(linv.at.begin(),linv.at.end(),linv.at.begin()); linv.v.resize(linv.at.back()); auto p=linv.at; for(int i=0;i<N;i++) for(int o=0;o<(int)L[i].o.size();o++) for(int m:L[i].o[o].marks) if(m>=0) linv.v[p[m]++]=obase[i]+o; }
static mutex mu; struct Found{ int mm,t,r,s; vector<int> c; int n=0; double stiff=0; int fch=0; double blame=0; }; static vector<Found> best; static long long nComplete=0; static double endT; static string outName="found.txt"; static const int MaxStart=6;
static double blame(double stiff,double fch){ return wS*stiff+wF*fch; }
static double value(int mm,int t,int r){ return wM*mm+wT*t+wR*r; }
static string half(const Opt&o){ string s; bool prevX=true; for(int i=0;i<16;i++){ const Pn&p=i<15?lists[i][o.pn[i]]:HL[o.pn[15]]; if(p.x){ s+='-'; prevX=true; } else { if(!prevX) s+='.'; s+=p.s; prevX=false; } } return s; }
static void record(const vector<int>&c){ int R=starts.size(); int mm=0,D=0; for(int i=0;i<N;i++){mm+=L[i].o[c[i]].mm;D+=L[i].o[c[i]].delight>0;} Found f; double bv=-1; for(int s=0;s<R;s++){ int t=0,r=0; for(int i=0;i<N;i++){ t+=tot[i][(size_t)c[i]*R+s]; r+=r56[i][(size_t)c[i]*R+s]; } if(value(mm,t,r)>bv){bv=value(mm,t,r); f.mm=mm;f.t=t;f.r=r;f.s=s;f.c=c;} } for(int i=0;i<N;i++){ f.n+=L[i].o[c[i]].nm>0; f.stiff+=L[i].o[c[i]].stiff; f.fch+=L[i].o[c[i]].fch; } f.blame=blame(f.stiff,f.fch);
  lock_guard<mutex> g(mu); nComplete++; for(auto&b:best) if(b.mm>=f.mm&&b.t>=f.t&&b.r>=f.r&&b.n>=f.n&&b.blame<=f.blame) return; best.erase(remove_if(best.begin(),best.end(),[&](const Found&b){return f.mm>=b.mm&&f.t>=b.t&&f.r>=b.r&&f.n>=b.n&&f.blame<=b.blame;}),best.end()); best.push_back(f); FILE*o=fopen(outName.c_str(),"a"); fprintf(o,"%.0fs %d (%d/%d) start %d delight %d named %d stiff %.2f false %d |",now(),f.mm,f.t,f.r,f.s,D,f.n,f.stiff,f.fch); for(int i=0;i<N;i++) fprintf(o,"%s%s",i?" ":"",half(L[i].o[c[i]]).c_str()); fprintf(o,"\n"); fclose(o); }
struct Ann{ mt19937_64 rng; vector<int16_t> E[4]; vector<uint8_t> P; vector<int> cur; int sc[64]={0}; long long visits=0,changed=0; vector<float> fv; vector<double> acc; vector<int> idx;
  Ann(U seed):rng(seed){ for(int k=0;k<4;k++) E[k].assign(base[k][N],0); P.assign(obase[N],0); cur.assign(N,-1); fv.resize(obase[N]); size_t m=0; for(auto&l:L)m=max(m,l.o.size()); acc.resize(m); idx.resize(m); for(int i=0;i<N;i++) put(i,rng()%L[i].o.size(),1); }
  void slice(int k,int i,int s,int d){ int16_t*e=E[k].data(); const int*v=inv[k].v.data(); for(int r:L[i].sl[k][s]){ const int*w=&inv[k].own[(size_t)r*(N+1)+i]; for(int p=inv[k].at[r];p<w[0];p++) e[v[p]]+=d; for(int p=w[1];p<inv[k].at[r+1];p++) e[v[p]]+=d; } }
  void put(int i,int o,int d){ for(int k=0;k<4;k++) slice(k,i,L[i].o[o].s[k],d); lines(i,o,d); sc[L[i].o[o].start]+=d; cur[i]=d>0?o:-1; }
  void lines(int i,int o,int d){ for(int m:L[i].o[o].marks) if(m>=0) for(int p=linv.at[m];p<linv.at[m+1];p++){ int x=linv.v[p]; if(x<obase[i]||x>=obase[i+1]) P[x]+=d; } }
  void swap(int i,int o){ int c=cur[i]; const Opt&a=L[i].o[c],&b=L[i].o[o]; for(int k=0;k<4;k++) if(a.s[k]!=b.s[k]){ slice(k,i,a.s[k],-1); slice(k,i,b.s[k],1);} lines(i,c,-1); lines(i,o,1); sc[a.start]--; sc[b.start]++; cur[i]=o; }
  // clashes of an option with the other letters: its own current choice is counted in E, so take that away
  int clashes(){ int n=0; for(int i=0;i<N;i++){ const Opt&o=L[i].o[cur[i]]; for(int k=0;k<4;k++) n+=E[k][base[k][i]+o.s[k]]; n+=P[obase[i]+cur[i]]; } n/=2; for(int s:sc) n+=2*max(0,s-MaxStart); return n; }
  void factors(int st,double bv){ int R=starts.size(); for(int i=0;i<N;i++) for(int o=0;o<(int)L[i].o.size();o++) fv[obase[i]+o]=exp(bv*(value(L[i].o[o].mm,tot[i][(size_t)o*R+st],r56[i][(size_t)o*R+st])+(L[i].o[o].nm?wN:0)-blame(L[i].o[o].stiff,L[i].o[o].fch)-14)); }
  bool visit(int i,const float*te,const float*ps){ visits++; int c=cur[i]; const Opt&a=L[i].o[c]; int n=L[i].o.size(); if(n==1) return false; int16_t e[4][1]; (void)e; const int16_t*E0=&E[0][base[0][i]],*E1=&E[1][base[1][i]],*E2=&E[2][base[2][i]],*E3=&E[3][base[3][i]];
    // remove this letter from the counts
    sc[a.start]--; const Opt*o=L[i].o.data(); const uint8_t*p=&P[obase[i]]; const float*f=&fv[obase[i]]; double t=0; int m=0;
    for(int x=0;x<n;x++){ int q=E0[o[x].s[0]]+E1[o[x].s[1]]+E2[o[x].s[2]]+E3[o[x].s[3]]+p[x]; if(q<32){ float w=te[q]*f[x]; if(sc[o[x].start]>=MaxStart) w*=ps[0]; t+=w; acc[m]=t; idx[m++]=x; } }
    int y=c; if(m){ double u=uniform_real_distribution<double>(0,t)(rng); y=idx[lower_bound(acc.begin(),acc.begin()+m,u)-acc.begin()]; }
    sc[a.start]++; if(y!=c){ swap(i,y); changed++; } return y!=c; }
};
struct Par{ double bc0=1.0,bc1=3.6,bv0=0.1,bv1=0.33; long sweeps=2000; }; static Par par; static vector<int> useStarts;
static void work(int t,U seed){ mt19937_64 r(seed*7919+t); int run=0; while(now()<endT){ Ann a(r()); int st=useStarts[(run*3+t)%useStarts.size()]; run++; double bvEnd=par.bv1*(0.6+0.8*(r()%1000)/1000.0); float te[32],ps; int minc=999; bool any=false; double t0=now(); int bm=0;
    auto cool=[&](double x0,double x1,long sweeps){ for(long s=0;s<sweeps&&now()<endT;s++){ double x=x0+(x1-x0)*s/sweeps; if(s%20==0){ double bc=par.bc0*pow(par.bc1/par.bc0,x),bv=par.bv0*pow(bvEnd/par.bv0,x); for(int q=0;q<32;q++) te[q]=exp(-bc*q); ps=exp(-2*bc); a.factors(st,bv); }
        for(int k=0;k<N;k++){ if(a.visit(a.rng()%N,te,&ps)){ int c=a.clashes(); if(c<minc) minc=c; if(c==0){ any=true; record(a.cur); } } } } };
    cool(0,1,par.sweeps); int c1=a.clashes(); for(int h=0;h<4&&now()<endT;h++) cool(0.55,1,par.sweeps/3); lock_guard<mutex> g(mu); printf("%.0fs thread %d start %d run %.0fs, %.1fk visits/s, %.0f%% changed, first cool %d clashes, fewest %d%s\n",now(),t,st,now()-t0,a.visits/1000.0/(now()-t0),100.0*a.changed/a.visits,c1,minc,any?" COMPLETE":""); fflush(stdout); (void)bm; } }
// Copies at a ladder of temperatures, which exchange places: the hot ones keep finding new sets for the cold ones to polish
static int nTemps=10; static double pc0=1.25,pc1=4.5,pv0=0.08,pv1=0.6;
static double valOf(const vector<int>&c,int st){ int R=starts.size(); double v=0; for(int i=0;i<N;i++) v+=value(L[i].o[c[i]].mm,tot[i][(size_t)c[i]*R+st],r56[i][(size_t)c[i]*R+st])+(L[i].o[c[i]].nm?wN:0)-blame(L[i].o[c[i]].stiff,L[i].o[c[i]].fch); return v; }
static vector<int> initSet;
static void loadInit(string file){ ifstream f(file); string l; getline(f,l); stringstream g(l.substr(l.find('|')+1)); for(int i=0;i<N;i++){ string h; g>>h; int at=-1; for(int o=0;o<(int)L[i].o.size();o++) if(half(L[i].o[o])==h) at=o; if(at<0){ printf("letter %c has no option %s\n",L[i].name,h.c_str()); exit(1); } initSet.push_back(at); } }
static void ladder(int t,U seed){ mt19937_64 r(seed*104729+t); int st=useStarts[t%useStarts.size()]; int K=nTemps; vector<Ann*> a; for(int k=0;k<K;k++) a.push_back(new Ann(r())); if(!initSet.empty()) for(int k=0;k<K;k++) for(int i=0;i<N;i++) a[k]->swap(i,initSet[i]); vector<vector<float>> fv(K),te(K,vector<float>(32)); vector<float> ps(K); vector<double> bc(K),bv(K); vector<int> C(K); vector<double> V(K); vector<long> sw(K),tr(K),zero(K); 
  for(int k=0;k<K;k++){ double x=k/(double)(K-1); bc[k]=pc0*pow(pc1/pc0,x); bv[k]=pv0*pow(pv1/pv0,x); a[k]->factors(st,bv[k]); fv[k]=a[k]->fv; for(int q=0;q<32;q++) te[k][q]=exp(-bc[k]*q); ps[k]=exp(-2*bc[k]); }
  // fv belongs to the temperature and the counts to the copy, so exchange the fv with the copies
  double last=now(); long rounds=0; double topV=0; while(now()<endT){ for(int k=0;k<K;k++){ a[k]->fv.swap(fv[k]); for(int z=0;z<N;z++) if(a[k]->visit(a[k]->rng()%N,te[k].data(),&ps[k])&&k>=K/2&&a[k]->clashes()==0){ zero[k]++; double v=valOf(a[k]->cur,st); if(v>topV-6) record(a[k]->cur); topV=max(topV,v);} a[k]->fv.swap(fv[k]); C[k]=a[k]->clashes(); V[k]=valOf(a[k]->cur,st); }
    for(int k=rounds%2;k+1<K;k+=2){ double d=(bc[k]-bc[k+1])*(C[k]-C[k+1])-(bv[k]-bv[k+1])*(V[k]-V[k+1]); tr[k]++; if(d>=0||exp(d)>(r()%1000003)/1000003.0){ swap(a[k],a[k+1]); swap(C[k],C[k+1]); swap(V[k],V[k+1]); sw[k]++; } } rounds++;
    if(now()-last>(endT-now()>3600?600:endT>400?120:30)){ last=now(); lock_guard<mutex> g(mu); printf("%.0fs thread %d start %d rounds %ld best value %.1f clashes",now(),t,st,rounds,topV); for(int k=0;k<K;k++) printf(" %d",C[k]); printf(" swaps%%"); for(int k=0;k+1<K;k++) printf(" %ld",100*sw[k]/max(1L,tr[k])); printf(" complete"); for(int k=0;k<K;k++) printf(" %ld",zero[k]); printf("\n"); fflush(stdout); } } }
int main(int argc,char**argv){ now(); map<string,string> A; for(int i=1;i<argc;i++){ string s=argv[i]; auto e=s.find('='); A[s.substr(0,e)]=s.substr(e+1);} auto num=[&](string k,double d){return A.count(k)?atof(A[k].c_str()):d;}; if(A.count("names")){ ifstream f(A["names"]); string l; while(getline(f,l)){ stringstream g(l); string w,q; if(l[0]=='8'){g>>w;q="8 ";} for(int i=0;i<16;i++){g>>w;q+=w;q+=' ';} g>>w; named[q]=w[0]; } }
  allowDelight=num("delight",0); maxPair=num("maxpair",24); minPairs=num("minpairs",1); wM=num("wm",0.1); wT=num("wt",1); wR=num("wr",1); wS=num("ws",0); wF=num("wf",0); par.sweeps=num("sweeps",2000); par.bc0=num("bc0",1.0); par.bc1=num("bc1",3.6); par.bv0=num("bv0",0.1); par.bv1=num("bv1",0.33); if(A.count("out")) outName=A["out"]; wN=num("wn",0); nTemps=num("temps",0); pc0=num("pc0",pc0); pc1=num("pc1",pc1); pv0=num("pv0",pv0); pv1=num("pv1",pv1);
  auto mkl=[&](string s){ vector<Pn> v; stringstream f(s); string w; while(f>>w) v.push_back(mk(w)); return v; }; P12=mk("12"); P18=mk("18"); no8=A.count("no8")?A["no8"]:""; auto s1=mkl("- 38 36 34 58 56"),i1=mkl("14 1458 16 18"),s2=mkl("- 12 56 58"),i2=mkl("16 18 36 38"),s3=mkl("- 12 14 34"),i3=mkl("18 1258 1458 38 58"),s4=mkl("- 12 14 16 34 36 56"); lists={s1,s1,s1,i1,s2,s2,s2,i2,s3,s3,s3,i3,s4,s4,s4}; HL=mkl("18 38 58 78");
  { ifstream f("rowmusic.txt"); string s; int a,b,c,d; vector<int> cnt(4,0); while(f>>s>>a>>b>>c>>d){ int q=rankOf(parseRow(s)); mTot[q]=a;mR[q]=b;mQ[q]=c;mM[q]=d; } Row r; for(int i=0;i<8;i++)r[i]=i; do{ int q=rankOf(r),p=0; while(r[p])p++; secOf[q]=p/2; inSec[q]=cnt[p/2]++; }while(next_permutation(r.begin(),r.end())); }
  { ifstream f(A["plan"]); string line; while(getline(f,line)){ stringstream g(line); string a; int o; if(!(g>>a>>o)) continue; Letter l; l.name=a[0]; l.order=o; string s; while(g>>s) l.lh.push_back(parseRow(s)); L.push_back(l);} N=L.size(); }
  Row H=parseRow("13527486"); vector<Row> PL(7); for(int i=0;i<8;i++)PL[0][i]=i; for(int j=1;j<7;j++) for(int i=0;i<8;i++) PL[j][i]=PL[j-1][H[i]]; set<Row> ss;
  for(auto&l:L) for(auto&h:l.lh){ Row e; for(int i=0;i<8;i++) e[i]=h[PL[(l.order-1)%6+1][i]]; l.le.push_back(ap(e,l.order>6?P18:P12)); if(h[6]==6&&h[7]==7) ss.insert(h); } for(auto&h:ss) starts.push_back(h); S0=starts.size(); for(auto&h:ss){ Row b=ap(h,P12); bool there=false; for(auto&l:L) for(auto&e:l.le) there|=e==b; starts.push_back(there?b:h); }
  vector<vector<array<uint16_t,224>>> dummy; if(A.count("table")){ vector<Letter> J; { ifstream f(A["table"]); string line; while(getline(f,line)){ stringstream g(line); Letter l; string s; g>>s>>l.order; while(g>>s) l.lh.push_back(parseRow(s)); for(auto&h:l.lh){ Row e; for(int i=0;i<8;i++) e[i]=h[PL[(l.order-1)%6+1][i]]; l.le.push_back(ap(e,l.order>6?P18:P12)); } J.push_back(l);} }
    int R=starts.size(); vector<vector<uint8_t>> pm(R,vector<uint8_t>(40320)); { vector<Row> all(40320); Row r; for(int i=0;i<8;i++)r[i]=i; do all[rankOf(r)]=r; while(next_permutation(r.begin(),r.end())); for(int s=0;s<R;s++){ Row inv; for(int i=0;i<8;i++) inv[starts[s][i]]=i; for(int q=0;q<40320;q++){ Row t; for(int i=0;i<8;i++) t[i]=inv[all[q][i]]; int z=rankOf(t); pm[s][q]=mTot[z]+mR[z]; } } }
    vector<vector<int>> full(4,vector<int>(10080)); for(int q=0;q<40320;q++) full[secOf[q]][inSec[q]]=q; vector<string> out(J.size()); atomic<int> nx{0}; vector<thread> th; for(int t=0;t<(int)num("threads",3);t++) th.emplace_back([&]{ int j; while((j=nx++)<(int)J.size()){ Letter l=J[j]; enumerateLetter(l,dummy); int n=l.o.size(); string o=to_string(n); vector<float> x(n); vector<float> a[4]; for(int s=0;s<R;s++){ for(int k=0;k<4;k++){ a[k].assign(l.sl[k].size(),0); for(size_t z=0;z<l.sl[k].size();z++) for(int r:l.sl[k][z]) a[k][z]+=pm[s][full[k][r]]; } for(int i=0;i<n;i++) x[i]=a[0][l.o[i].s[0]]+a[1][l.o[i].s[1]]+a[2][l.o[i].s[2]]+a[3][l.o[i].s[3]]+wM*l.o[i].mm; int q=max(1,n/50); float t=0; if(n){ nth_element(x.begin(),x.begin()+q-1,x.end(),greater<float>()); for(int i=0;i<q;i++) t+=x[i]/q; } char b[16]; snprintf(b,16," %.2f",t); o+=b; } out[j]=o; } }); for(auto&t:th)t.join(); FILE*f=fopen(outName.c_str(),"w"); for(auto&o:out) fprintf(f,"%s\n",o.c_str()); fclose(f); printf("%.0fs table done\n",now()); return 0; } { vector<thread> th; atomic<int> nx{0}; int T=num("threads",3); for(int t=0;t<T;t++) th.emplace_back([&]{int i;while((i=nx++)<N) enumerateLetter(L[i],dummy);}); for(auto&t:th)t.join(); for(auto&l:L){ for(size_t i=0;i<l.o.size();i++) for(int k=0;k<9;k++) l.o[i].marks[k]=k==8&&!l.hs[i][8]?-1:lineIds.emplace(l.hs[i][k],(int)lineIds.size()).first->second; vector<array<U,9>>().swap(l.hs);} } size_t n=0; for(auto&l:L) n+=l.o.size(); printf("%.1fs methods %zu, blue lines %zu\n",now(),n,lineIds.size()); if(num("prune",1)) prune(); n=0; size_t dl=0; for(auto&l:L){ n+=l.o.size(); for(auto&o:l.o) dl+=o.delight>0; printf("%c%d:%zu(%zu,%zu,%zu,%zu) ",l.name,l.order,l.o.size(),l.sl[0].size(),l.sl[1].size(),l.sl[2].size(),l.sl[3].size()); } printf("\n%.1fs after pruning %zu, of which Delight %zu\n",now(),n,dl); for(auto&l:L) if(l.o.empty()){ printf("NO METHODS for %c\n",l.name); return 0; }
  music(); if(num("top",1)<1&&A.count("start")){ int R=starts.size(),st=num("start",0); for(int i=0;i<N;i++){ int n=L[i].o.size(); vector<double> v(n); for(int o=0;o<n;o++) v[o]=value(L[i].o[o].mm,tot[i][(size_t)o*R+st],r56[i][(size_t)o*R+st])+(L[i].o[o].nm?3:0)-blame(L[i].o[o].stiff,L[i].o[o].fch); int k=max<int>(min(n,1500),n*num("top",1)); if(k>=n) continue; auto w=v; nth_element(w.begin(),w.begin()+k-1,w.end(),greater<double>()); double c=w[k-1]; int z=0; for(int o=0;o<n;o++) if(v[o]>=c){ L[i].o[z]=L[i].o[o]; for(int s=0;s<R;s++){ tot[i][(size_t)z*R+s]=tot[i][(size_t)o*R+s]; r56[i][(size_t)z*R+s]=r56[i][(size_t)o*R+s]; } z++; } L[i].o.resize(z); tot[i].resize((size_t)z*R); r56[i].resize((size_t)z*R); } } { size_t a=0,b=0; for(auto&l:L) for(auto&o:l.o){a++;b+=o.nm>0;} printf("methods in play %zu, already named %zu\n",a,b); } index(); { int R=starts.size(); vector<pair<double,int>> v; for(int s=0;s<R;s++){ double t=0; for(int i=0;i<N;i++){ vector<int> x; for(int o=0;o<(int)L[i].o.size();o++) x.push_back(tot[i][(size_t)o*R+s]+r56[i][(size_t)o*R+s]); sort(x.rbegin(),x.rend()); int q=max<int>(1,x.size()/50); for(int j=0;j<q;j++) t+=x[j]/(double)q; } v.push_back({-t,s}); } sort(v.begin(),v.end()); int us=num("starts",3); printf("starts by top 2%% music:"); for(int j=0;j<(int)v.size();j++){ if(j<us) useStarts.push_back(v[j].second); if(j<8) printf(" %d%s:%.0f",v[j].second,v[j].second>=S0?"b":"",-v[j].first); } printf("\n%.1fs ready\n",now()); fflush(stdout); }
  if(A.count("start")) useStarts={(int)num("start",0)}; if(A.count("init")) loadInit(A["init"]); double secs=num("secs",30); endT=now()+secs; int T=num("threads",3); vector<thread> th; for(int t=0;t<T;t++) { if(num("temps",0)>0) th.emplace_back(ladder,t,(U)num("seed",1)); else th.emplace_back(work,t,(U)num("seed",1)); } for(auto&t:th)t.join(); sort(best.begin(),best.end(),[](const Found&a,const Found&b){return value(a.mm,a.t,a.r)-a.blame>value(b.mm,b.t,b.r)-b.blame;}); printf("complete sets %lld, best:",nComplete); for(int i=0;i<(int)best.size()&&i<10;i++) printf(" %d (%d/%d)%s",best[i].mm,best[i].t,best[i].r,best[i].s>=S0?"b":""); printf("\n"); }
