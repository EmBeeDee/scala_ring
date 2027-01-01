// hyb SECONDS SAME THREADS WHOLE PART WANT SEED OUT GATE: one sign; one group of WHOLE methods on whole courses and one of PART methods in seven part courses,
// WANT of which have an 8ths place lead end and no calls. Everything joined by bobs alone, so WHOLE must be even.
#include <algorithm>
#include <array>
#include <chrono>
#include <cmath>
#include <cstdio>
#include <fstream>
#include <functional>
#include <map>
#include <mutex>
#include <random>
#include <set>
#include <sstream>
#include <string>
#include <thread>
#include <vector>
using namespace std; typedef unsigned long long U; struct P{array<int,7> c;U m;}; struct B{int x;U m;}; typedef array<short,7> S7;
static const int LL[3]={0,1,6}; static vector<P> pl; static vector<B> bobs; static vector<S7> sev;
struct G{ S7 c; int in,fr; U all,at[3]; };
static void avail(G&g){ g.all=0; for(int x=0;x<3;x++) g.at[x]=0; for(int i=0;i<7;i++){ g.all|=1ULL<<g.c[i]; for(int x=0;x<3;x++){ int k=(i-LL[x]+7)%7; if((g.in>>k&1)&&!(g.fr>>k&1)) g.at[x]|=1ULL<<g.c[i]; } } }
static int pieces(U s,const G&g){ U all=s|g.all; vector<U> p; for(U m=all;m;m&=m-1) p.push_back(m&-m); for(auto&b:bobs) if(((s|g.at[b.x])&b.m)==b.m){ int f=-1; for(int i=0;i<(int)p.size();i++) if(p[i]&b.m){ if(f<0) f=i; else { p[f]|=p[i]; p[i]=p.back(); p.pop_back(); i--; } } } return p.size(); }
int main(int argc,char**argv){ double secs=atof(argv[1]); int same=atoi(argv[2]),T=atoi(argv[3]),K=atoi(argv[4]),np=atoi(argv[5]),want=atoi(argv[6]),seed=atoi(argv[7]); double gate=atof(argv[9]);
 { ifstream f("../chk/placements.txt"); P p; while(f>>p.c[0]>>p.c[1]>>p.c[2]>>p.c[3]>>p.c[4]>>p.c[5]>>p.c[6]){ p.m=0; map<int,int> n; int mx=0; for(int c:p.c){ p.m|=1ULL<<c; mx=max(mx,++n[c]); } if(mx<=same) pl.push_back(p); } }
 { ifstream f("links-bs.txt"); string line; set<pair<int,U>> seen; while(getline(f,line)){ stringstream s(line); int l,n,c; s>>l>>n; if(n!=3) continue; U m=0; bool ok=true; for(int i=0;i<3;i++){ s>>c; if(c>59) ok=false; else m|=1ULL<<c; } int x=l==0?0:l==1?1:2; if(ok&&seen.insert({x,m}).second) bobs.push_back({x,m}); } }
 { ifstream f("cmusic.txt"); vector<string> C(120); float a,b; for(auto&c:C) f>>c>>a>>b; int pos[60][5]; for(int c=0;c<60;c++) for(int q=0;q<5;q++) pos[c][q]=2+C[c].find(char('2'+q));
   for(int c0=0;c0<60;c0++){ S7 a; a[0]=c0; int used[5]; for(int q=0;q<5;q++) used[q]=1<<(pos[c0][q]%7); function<void(int)> go=[&](int j){ if(j==7){ sev.push_back(a); return; } for(int c=c0+1;c<60;c++){ bool ok=true; for(int i=0;i<j&&ok;i++) ok=a[i]!=c; for(int q=0;q<5&&ok;q++) ok=!(used[q]>>((pos[c][q]+j)%7)&1); if(!ok) continue; for(int q=0;q<5;q++) used[q]|=1<<((pos[c][q]+j)%7); a[j]=c; go(j+1); for(int q=0;q<5;q++) used[q]&=~(1<<((pos[c][q]+j)%7)); } }; go(1); } }
 vector<pair<int,int>> opt; for(int in=0;in<128;in++) if(__builtin_popcount(in)==np) for(int fr=0;fr<128;fr++){ if((fr&~in)||__builtin_popcount(fr)!=want) continue; bool ok=true; for(int k=0;k<7;k++) if(fr>>k&1){ int p=(k+6)%7; ok&=!(in>>p&1)||(fr>>p&1); } if(ok) opt.push_back({in,fr}); }
 printf("%zu placements, %zu bobs, %zu sevens, %zu patterns\n",pl.size(),bobs.size(),sev.size(),opt.size()); fflush(stdout);
 auto t0=chrono::steady_clock::now(); auto now=[&]{ return chrono::duration<double>(chrono::steady_clock::now()-t0).count(); }; mutex mu; long steps=0,tried=0,runs=0; int found=0; map<int,long> left,pcs; double low=1e9; FILE*out=fopen(argv[8],"a"); vector<thread> th;
 for(int t=0;t<T;t++) th.emplace_back([&,t]{ mt19937_64 r(seed*1009+t); while(now()<secs){ G g; auto pat=[&]{ auto&q=opt[r()%opt.size()]; g.in=q.first; g.fr=q.second; }; g.c=sev[r()%sev.size()]; pat(); avail(g); U s=0;
   auto fill=[&](U&q){ int z=0; while(__builtin_popcountll(q)<K&&z++<400){ U add=0; if(r()%4){ auto&b=bobs[r()%bobs.size()]; if(((q|g.at[b.x])&b.m)==0) continue; if(((b.m&g.all)&~g.at[b.x])!=0) continue; add=b.m&~g.all; } else add=1ULL<<(r()%60)&~g.all; if(__builtin_popcountll(q|add)<=K) q|=add; } return __builtin_popcountll(q)==K; };
   if(!fill(s)) continue; auto cost=[&](U s){ static thread_local int n[420]; fill_n(n,420,0); for(auto&p:pl) if((p.m&~s)==0) for(int l=0;l<7;l++) n[p.c[l]*7+l]++; double e=0; for(U m=s;m;m&=m-1){ int c=__builtin_ctzll(m); for(int l=0;l<7;l++){ int k=n[c*7+l]; e+=k?1.0/k:3; } } return e; };
   double cv=cost(s); int pc=pieces(s,g); double e=cv+4*(pc-1); static const int N=argc>10?atoi(argv[10]):6000; int bestPc=99; double bestCv=1e9; set<U> done;
   for(int step=0;step<N&&now()<secs;step++){ double te=3.0*pow(0.03,step/(double)N); U q=s; G o=g; int w=r()%10; if(w==0){ pat(); avail(g); } else if(w==1){ g.c=sev[r()%sev.size()]; avail(g); if(__builtin_popcountll(g.all&q)>3){ g=o; continue; } q&=~g.all; } else { int drop=1+r()%2; for(int i=0;i<drop;i++){ int k=r()%__builtin_popcountll(q); U m=q; while(k--) m&=m-1; q&=~(m&-m); } }
     if(!fill(q)){ g=o; continue; } double c2=q==s?cv:cost(q); int p2=pieces(q,g); double f=c2+4*(p2-1); { lock_guard<mutex> k(mu); steps++; } if(f<=e||exp((e-f)/te)>(r()%1000000)/1e6){ s=q; e=f; cv=c2; pc=p2; } else { g=o; continue; }
     bestPc=min(bestPc,pc); if(pc==1) bestCv=min(bestCv,cv);
     if(pc==1&&cv<gate&&done.insert(s).second){ vector<P> in; for(auto&p:pl) if((p.m&~s)==0) in.push_back(p); int best=0; long nodes=0; bool ok=false; vector<int> ch; vector<vector<int>> by(420); for(int i=0;i<(int)in.size();i++) for(int l=0;l<7;l++) by[in[i].c[l]*7+l].push_back(i); vector<char> used(420,0);
       function<void()> go=[&]{ if(ok||++nodes>4000) return; best=max(best,(int)ch.size()); if((int)ch.size()==K){ ok=true; return; } int bn=1e9; vector<int> bo; for(U m=s;m;m&=m-1){ int c=__builtin_ctzll(m); for(int l=0;l<7;l++) if(!used[c*7+l]){ vector<int> v; for(int i:by[c*7+l]){ bool f=true; for(int j=0;j<7&&f;j++) f=!used[in[i].c[j]*7+j]; if(f){ v.push_back(i); if((int)v.size()>=bn) break; } } if((int)v.size()<bn){ bn=v.size(); bo=v; if(!bn) return; } } } shuffle(bo.begin(),bo.end(),r); for(int i:bo){ for(int j=0;j<7;j++) used[in[i].c[j]*7+j]=1; ch.push_back(i); go(); if(ok) return; ch.pop_back(); for(int j=0;j<7;j++) used[in[i].c[j]*7+j]=0; } };
       go(); { lock_guard<mutex> k(mu); tried++; left[K-best]++; } if(ok){ vector<B> v,use; for(auto&b:bobs) if(((s|g.at[b.x])&b.m)==b.m) v.push_back(b); bool j=false; for(int z=0;z<3000&&!j;z++){ shuffle(v.begin(),v.end(),r); int p[60]; for(int i=0;i<60;i++) p[i]=i; auto f=[&](int x){ while(p[x]!=x) x=p[x]; return x; }; int n=K+7; use.clear(); for(auto&b:v){ int a[3],k=0; for(U m=b.m;m;m&=m-1) a[k++]=f(__builtin_ctzll(m)); if(a[0]==a[1]||a[1]==a[2]||a[0]==a[2]) continue; p[a[1]]=a[0]; p[a[2]]=a[0]; use.push_back(b); n-=2; } j=n==1; }
         lock_guard<mutex> k(mu); found++; printf("%.0fs FOUND%s\n",now(),j?", joined by bobs":", but no calling"); fflush(stdout); if(j){ fprintf(out,"%d+%d want %d |",K,np,want); for(int i=0;i<7;i++) fprintf(out,"%s%d",i?",":"",g.c[i]); fprintf(out," %d %d |",g.in,g.fr); for(int i:ch){ fprintf(out," "); for(int l=0;l<7;l++) fprintf(out,"%s%d",l?",":"",in[i].c[l]); } fprintf(out," #"); for(auto&b:use){ fprintf(out," %d:",LL[b.x]); int k=0; for(U m=b.m;m;m&=m-1) fprintf(out,"%s%d",k++?",":"",__builtin_ctzll(m)); } fprintf(out,"\n"); fflush(out); } break; } } }
   lock_guard<mutex> k(mu); runs++; pcs[bestPc]++; low=min(low,bestCv); } }); for(auto&x:th) x.join();
 printf("%d+%d want %d: %ld anneals, %ld steps, fewest pieces",K,np,want,runs,steps); for(auto&x:pcs) printf(" %d(x%ld)",x.first,x.second); printf("; best cover %.1f; %ld sharings tried, methods short:",low,tried); for(auto&x:left) printf(" %d(x%ld)",x.first,x.second); printf("; found %d\n",found); }
