// irr SECONDS SEED ORDER STEPS PARTS NODES OUT: bobs-only callings of 161 different leads, whole courses or not, whose leads can be shared out so that all 23 methods have all the work.
// Every method has the same lead head order ORDER (1 to 6). PARTS is the least number of courses which must be only partly rung.
#include <algorithm>
#include <array>
#include <chrono>
#include <cmath>
#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <fstream>
#include <map>
#include <random>
#include <set>
#include <sstream>
#include <string>
#include <vector>
using namespace std; typedef unsigned long long U; typedef array<U,7> Cells; typedef array<U,32> V32;
static int cnt(U m){ return __builtin_popcountll(m); }
static string CO[60]; static vector<array<unsigned char,7>> tile; static int place[60][7][5]; // where bells 2-6 stand in the lead head of a course at each position
static int bob[7][60], unbob[7][60]; // the course a bob leads to, by the position of the next lead head
static string ap(const string&r,const string&p){ string x(8,' '); for(int i=0;i<8;i++) x[i]=r[p[i]-'1']; return x; }
static int G,gate[3]; static vector<int> run[3]; // run[q]: the positions rung in one course from gate q up to the next gate

struct State{ int p[69]; U used[3]; Cells c; };
static void cells(State&s){ for(auto&x:s.used) x=0; for(auto&x:s.c) x=0; for(int i=0;i<69;i++) s.used[i%3]|=1ULL<<s.p[i]; for(int q=0;q<3;q++) for(int l:run[q]) s.c[l]=s.used[q]; }
static int wayCount; static int through[7][60];
static double cover(const Cells&c){ memset(through,0,sizeof through); wayCount=0; for(auto&t:tile){ if(!(c[0]>>t[0]&1)||!(c[1]>>t[1]&1)||!(c[2]>>t[2]&1)||!(c[3]>>t[3]&1)||!(c[4]>>t[4]&1)||!(c[5]>>t[5]&1)||!(c[6]>>t[6]&1)) continue; wayCount++; for(int l=0;l<7;l++) through[l][t[l]]++; } double e=0; for(int l=0;l<7;l++) for(U m=c[l];m;m&=m-1){ int n=through[l][__builtin_ctzll(m)]; e+=n?1.0/n:3; } return e; }
static int balance(const Cells&c){ int n[5][9]={}; for(int l=0;l<7;l++) for(U m=c[l];m;m&=m-1) for(int b=0;b<5;b++) n[b][place[__builtin_ctzll(m)][l][b]]++; int e=0; for(auto&x:n) for(int k=2;k<9;k++) e+=abs(x[k]-23); return e; }
static int parts(const Cells&c){ U any=0,all=~0ULL; for(U x:c){ any|=x; all&=x; } return cnt(any&~all); }

struct Share{ vector<array<unsigned char,7>> w; vector<V32> by,clash; int N; long nodes,limit; int best; vector<int> ch;
  void set(const Cells&c){ w.clear(); for(auto&t:tile){ bool ok=true; for(int l=0;l<7&&ok;l++) ok=c[l]>>t[l]&1; if(ok&&w.size()<2048) w.push_back(t); } N=(w.size()+63)/64; int id[7][60],k=0; for(int l=0;l<7;l++) for(U m=c[l];m;m&=m-1) id[l][__builtin_ctzll(m)]=k++; by.assign(161,V32{}); for(size_t i=0;i<w.size();i++) for(int l=0;l<7;l++) by[id[l][w[i][l]]][i>>6]|=1ULL<<(i&63); clash.assign(w.size(),V32{}); for(size_t i=0;i<w.size();i++) for(int l=0;l<7;l++){ auto&b=by[id[l][w[i][l]]]; for(int z=0;z<N;z++) clash[i][z]|=b[z]; } }
  bool go(const V32&av,const array<char,161>&done,mt19937_64&r){ if(++nodes>limit) return false; best=max(best,(int)ch.size()); if(ch.size()==23) return true; int bn=1e9,bl=-1; for(int q=0;q<161;q++) if(!done[q]){ int n=0; for(int z=0;z<N;z++) n+=cnt(av[z]&by[q][z]); if(n<bn){ bn=n; bl=q; if(!n) return false; } } vector<int> o; for(int z=0;z<N;z++) for(U m=av[z]&by[bl][z];m;m&=m-1) o.push_back(z*64+__builtin_ctzll(m)); shuffle(o.begin(),o.end(),r); V32 a=av; for(int i:o){ V32 b=a; for(int z=0;z<N;z++) b[z]&=~clash[i][z]; auto d=done; for(int q=0;q<161;q++) if(by[q][i>>6]>>(i&63)&1) d[q]=1; ch.push_back(i); if(go(b,d,r)) return true; ch.pop_back(); a[i>>6]&=~(1ULL<<(i&63)); if(nodes>limit) return false; } return false; }
  int solve(long lim,mt19937_64&r){ best=0; ch.clear(); nodes=0; limit=lim; V32 a{}; for(size_t i=0;i<w.size();i++) a[i>>6]|=1ULL<<(i&63); array<char,161> d{}; return go(a,d,r)?1:nodes>limit?-1:0; } };

static bool start(State&s,mt19937_64&r){ // 23 whole courses joined by eleven bobs
  for(int tries=0;tries<1000;tries++){ U in=1ULL<<(r()%60); vector<pair<int,int>> use; for(int g=0;g<4000&&cnt(in)<23;g++){ int q=r()%3,a=r()%60,l=gate[q],b=bob[l][a],c=bob[l][b]; U m=1ULL<<a|1ULL<<b|1ULL<<c; if(cnt(m&in)==1){ in|=m; use.push_back({q,a}); } } if(cnt(in)<23) continue;
    int nx[3][60]; for(int q=0;q<3;q++) for(int c=0;c<60;c++) nx[q][c]=c; for(auto&u:use){ int l=gate[u.first],x=u.second; for(int i=0;i<3;i++){ nx[u.first][x]=bob[l][x]; x=bob[l][x]; } } int c=__builtin_ctzll(in); for(int i=0;i<69;i++){ s.p[i]=c; c=nx[(i+1)%3][c]; } if(c!=s.p[0]) continue; cells(s); if(cnt(s.used[0])==23&&cnt(s.used[1])==23&&cnt(s.used[2])==23) return true; }
  return false; }
static bool reroute(State&s,mt19937_64&r){ // rings one stretch another way between the same two leads
  int k=6+r()%13,i=r()%69; U free[3]; for(int q=0;q<3;q++) free[q]=~s.used[q]; int old[20]; for(int j=0;j<=k;j++){ old[j]=s.p[(i+j)%69]; if(j&&j<k) free[(i+j)%3]|=1ULL<<old[j]; }
  int f=k/2; struct P{ signed char v[10]; }; static thread_local vector<P> F,B; F.assign(1,P{}); F[0].v[0]=old[0]; for(int j=1;j<=f;j++){ vector<P> n; int q=(i+j)%3,l=gate[q]; for(auto&x:F) for(int b=0;b<2;b++){ int c=b?bob[l][(int)x.v[j-1]]:x.v[j-1]; if(!(free[q]>>c&1)) continue; bool ok=true; for(int z=j-3;z>=0&&ok;z-=3) ok=x.v[z]!=c; if(!ok) continue; P y=x; y.v[j]=c; n.push_back(y); } F.swap(n); }
  int g=k-f; B.assign(1,P{}); B[0].v[0]=old[k]; for(int j=1;j<=g;j++){ vector<P> n; int q=(i+k-j)%3,l=gate[(i+k-j+1)%3]; for(auto&x:B) for(int b=0;b<2;b++){ int c=b?unbob[l][(int)x.v[j-1]]:x.v[j-1]; if(j<g&&!(free[q]>>c&1)) continue; bool ok=true; for(int z=j-3;z>=0&&ok;z-=3) ok=x.v[z]!=c; if(!ok) continue; P y=x; y.v[j]=c; n.push_back(y); } B.swap(n); }
  if(F.empty()||B.empty()) return false; vector<vector<int>> at(60); for(int x=0;x<(int)B.size();x++) at[(int)B[x].v[g]].push_back(x); for(int t=0;t<40;t++){ auto&x=F[r()%F.size()]; auto&o=at[(int)x.v[f]]; if(o.empty()) continue; auto&y=B[o[r()%o.size()]]; int v[20]; for(int j=0;j<=f;j++) v[j]=x.v[j]; for(int j=0;j<g;j++) v[k-j]=y.v[j]; bool same=true,ok=true; for(int j=1;j<k;j++) same&=v[j]==old[j]; if(same) continue; for(int a=1;a<k&&ok;a++) for(int b=a+3;b<k&&ok;b+=3) ok=v[a]!=v[b]; if(!ok) continue; for(int j=1;j<k;j++) s.p[(i+j)%69]=v[j]; cells(s); return true; } return false; }
static void flip(State&s,mt19937_64&r){ // calls or uncalls three bobs together, keeping one round block: the same leads in another order
  int i=r()%69,q=i%3,l=gate[q],in[60]; for(int&x:in) x=-1; for(int j=q;j<69;j+=3) in[s.p[j]]=j; int c0=s.p[i],c1=bob[l][c0],c2=bob[l][c1]; int a[3]={in[c0],in[c1],in[c2]}; if(a[1]<0||a[2]<0) return; sort(a,a+3); State t; int n=0; for(int j=a[0];j<a[1];j++) t.p[(a[0]+n++)%69]=s.p[j]; for(int j=a[2];j<a[0]+69;j++) t.p[(a[0]+n++)%69]=s.p[j%69]; for(int j=a[1];j<a[2];j++) t.p[(a[0]+n++)%69]=s.p[j];
  for(int j=0;j<69;j++){ int x=t.p[(j+68)%69],y=t.p[j]; if(y!=x&&y!=bob[gate[j%3]][x]) return; } cells(t); if(t.used[0]==s.used[0]&&t.used[1]==s.used[1]&&t.used[2]==s.used[2]) s=t; }

int main(int argc,char**argv){ if(argc<8){ printf("irr SECONDS SEED ORDER STEPS PARTS NODES OUT\n"); return 1; } double secs=atof(argv[1]); mt19937_64 r(atoll(argv[2])*7919+1); G=atoi(argv[3]); int N=atoi(argv[4]),want=atoi(argv[5]); long lim=atol(argv[6]);
  { ifstream f("cmusic.txt"); double a,b; for(auto&c:CO) if(!(f>>c>>a>>b)||c.size()!=5){ printf("cannot read cmusic.txt: run this from the fast folder\n"); return 1; } }
  map<string,pair<int,int>> where; static string LH[60][7]; for(int c=0;c<60;c++){ string h(8,'1'); h[4]=CO[c][0]; h[2]=CO[c][1]; h[1]=CO[c][2]; h[3]=CO[c][3]; h[5]=CO[c][4]; h[6]='7'; h[7]='8'; for(int l=0;l<7;l++){ LH[c][l]=h; where[h]={c,l}; for(int b=0;b<5;b++) place[c][l][b]=h.find(char('2'+b))+1; h=ap(h,"13527486"); } }
  memset(bob,-1,sizeof bob); int n3=0; for(int l:{0,1,6}) for(int c=0;c<60;c++){ string y=ap(LH[c][l],"12436587"); swap(y[1],y[2]); swap(y[4],y[5]); swap(y[6],y[7]); auto it=where.find(y); if(it==where.end()||it->second.second!=l) continue; bob[l][c]=it->second.first; unbob[l][it->second.first]=c; n3++; } if(n3!=180){ printf("bobs are wrong: %d\n",n3); return 1; }
  { ifstream f("../chk/placements.txt"); array<int,7> p; while(f>>p[0]>>p[1]>>p[2]>>p[3]>>p[4]>>p[5]>>p[6]){ map<int,int> n; int mx=0; for(int c:p) mx=max(mx,++n[c]); if(mx>3) continue; array<unsigned char,7> t; for(int l=0;l<7;l++) t[l]=p[l]; tile.push_back(t); } if(tile.size()<1000){ printf("cannot read placements.txt\n"); return 1; } }
  { vector<int> at; int l=0; for(int i=0;i<7;i++){ at.push_back(l); l=(l+G)%7; } int q=-1; for(int x:at){ if(x==0||x==1||x==6) gate[++q]=x; run[q].push_back(x); } } printf("%zu ways; gates %d %d %d with %zu %zu %zu leads\n",tile.size(),gate[0],gate[1],gate[2],run[0].size(),run[1].size(),run[2].size()); fflush(stdout);
  auto t0=chrono::steady_clock::now(); auto now=[&]{ return chrono::duration<double>(chrono::steady_clock::now()-t0).count(); }; FILE*out=fopen(argv[7],"a"); long steps=0,tried=0,gave=0; int anneals=0,found=0; set<Cells> had; map<int,long> deep;
  while(now()<secs){ State s; if(!start(s,r)){ printf("no start\n"); return 1; } double wb=0.35; auto cost=[&](const State&x,int&b,int&w,int&k){ b=balance(x.c); k=parts(x.c); double e=cover(x.c); w=wayCount; return e+wb*b+1.0*max(0,want-k); }; int b,w,k; double e=cost(s,b,w,k),least=1e9; long flat=0; int lb=0,lw=0,lk=0; int here=0;
    for(int z=0;z<N&&now()<secs;z++){ double te=1.5*pow(0.06,(double)z/N); if(z%200==0){ wb=0.35+1.65*z/N; e=cost(s,b,w,k); if(b==0&&z>N/3) least=min(least,e); } for(int j=0;j<3;j++) flip(s,r); State t=s; if(!reroute(t,r)) continue; steps++; int b2,w2,k2; double f=cost(t,b2,w2,k2); if(f<=e||exp((e-f)/te)>(r()%1000000)/1e6){ s=t; e=f; b=b2; w=w2; k=k2; flat+=b==0; if(b==0&&e<least){ least=e; lb=b; lw=w; lk=k; }
        if(z>N/3&&!b&&k>=want&&w>=250&&had.insert(s.c).second){ Share h; h.set(s.c); int v=h.solve(lim,r); tried++; here++; gave+=v<0; deep[h.best]++; if(v==1){ found++; printf("%.0fs FOUND: %d part courses, %d ways\n",now(),k,w); fflush(stdout); fprintf(out,"%d %d %d |",G,k,w); for(int x:s.p) fprintf(out," %d",x); fprintf(out," |"); for(int x:h.ch){ fprintf(out," "); for(int l=0;l<7;l++) fprintf(out,"%s%d",l?",":"",h.w[x][l]); } fprintf(out,"\n"); fflush(out); } } } }
    anneals++; if(anneals<=12||anneals%50==0){ printf("%.0fs anneal %d: least %.2f (balance %d, ways %d, part courses %d), balanced %ld, tried to share out %d\n",now(),anneals,least,lb,lw,lk,flat,here); fflush(stdout); } }
  printf("%d anneals, %ld steps, %ld sets tried, gave up on %ld, found %d; methods placed at best:",anneals,steps,tried,gave,found); for(auto&d:deep) printf(" %dx%ld",d.first,d.second); printf("\n"); }
