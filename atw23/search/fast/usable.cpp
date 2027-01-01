// For each size of whole-course group: which can be given lead head groups so that every course comes round after its seven leads?
#include <algorithm>
#include <array>
#include <atomic>
#include <chrono>
#include <cstdio>
#include <fstream>
#include <functional>
#include <mutex>
#include <string>
#include <thread>
#include <unordered_set>
#include <vector>
using namespace std; typedef unsigned long long U; typedef array<int,7> A; int perm[60][60]; U mv(U s,int*p){U r=0;while(s){r|=1ULL<<p[__builtin_ctzll(s)];s&=s-1;}return r;}
bool groups(const vector<A>&p,vector<int>&g){ int n=p.size(); vector<array<signed char,7>> at(60); for(auto&a:at)a.fill(-1); for(int i=0;i<n;i++)for(int l=0;l<7;l++)at[p[i][l]][l]=i; g.assign(n,0); vector<unsigned char> to(60,0); long nodes=0;
 function<bool(int)> go=[&](int k)->bool{ if(++nodes>200000)return false; if(k==n){ for(int c=0;c<60;c++)if(at[c][0]>=0){int l=0,z=0;do{l=(l+g[at[c][l]])%7;z++;}while(l);if(z!=7)return false;} return true;} int b=-1,bn=9,bm=0; for(int i=0;i<n;i++)if(!g[i]){int m=0,cn=0;for(int o=1;o<7;o++){bool ok=true;unsigned char tmp[7];for(int l=0;l<7&&ok;l++){int c=p[i][l],q=(l+o)%7;tmp[l]=0;ok=!(to[c]>>q&1);}if(ok){m|=1<<o;cn++;}}if(cn<bn){bn=cn;b=i;bm=m;if(!cn)return false;}} for(int o=1;o<7;o++)if(bm>>o&1){for(int l=0;l<7;l++)to[p[b][l]]|=1<<((l+o)%7);g[b]=o;if(go(k+1))return true;g[b]=0;for(int l=0;l<7;l++)to[p[b][l]]&=~(1<<((l+o)%7));} return false; }; return go(0); }
int main(int argc,char**argv){ {ifstream f("perms.txt");for(auto&p:perm)for(int&x:p)f>>x;} vector<A> pl;{ifstream f("../chk/placements.txt");A p;while(f>>p[0]>>p[1]>>p[2]>>p[3]>>p[4]>>p[5]>>p[6])pl.push_back(p);} vector<U> pm;for(auto&p:pl){U m=0;for(int c:p)m|=1ULL<<c;pm.push_back(m);} auto t0=chrono::steady_clock::now(); auto now=[&]{return chrono::duration<double>(chrono::steady_clock::now()-t0).count();};
 for(int n=6;n<=12;n++){ vector<U> all,reps;{ifstream f("../chk/all"+to_string(n)+".txt");U x;while(f>>x)all.push_back(x);} unordered_set<U> seen;for(U a:all)if(!seen.count(a)){reps.push_back(a);for(auto&p:perm)seen.insert(mv(a,p));} double lim=n<11?6:18; long tot=0,good=0;int sets=0,cut=0; atomic<int> nx{0}; mutex mu; vector<thread> th; double start=now(); for(int t=0;t<2;t++)th.emplace_back([&]{int z;while((z=nx++)<(int)reps.size()){ U s=reps[z]; vector<A> in;for(size_t i=0;i<pl.size();i++)if((pm[i]&~s)==0)in.push_back(pl[i]); vector<char> used(420,0);vector<A> ch;long lt=0,lg=0;bool stop=false;double t1=now(); vector<vector<int>> by(420);for(int i=0;i<(int)in.size();i++)for(int l=0;l<7;l++)by[in[i][l]*7+l].push_back(i); vector<int> g; function<void()> go=[&]{ if(stop)return; if((int)ch.size()==n){lt++;if(groups(ch,g))lg++;if(now()-t1>lim){stop=true;}return;} int bn=1e9;vector<int> bo;for(U m=s;m;m&=m-1){int c=__builtin_ctzll(m);for(int l=0;l<7;l++)if(!used[c*7+l]){vector<int> o;for(int i:by[c*7+l]){bool f=true;for(int j=0;j<7&&f;j++)f=!used[in[i][j]*7+j];if(f)o.push_back(i);}if((int)o.size()<bn){bn=o.size();bo=o;if(!bn)return;}}} for(int i:bo){for(int j=0;j<7;j++)used[in[i][j]*7+j]=1;ch.push_back(in[i]);go();ch.pop_back();for(int j=0;j<7;j++)used[in[i][j]*7+j]=0;} }; go(); lock_guard<mutex> q(mu);tot+=lt;good+=lg;sets+=lg>0;cut+=stop;}}); for(auto&x:th)x.join();
  printf("%d methods: %zu different sets of courses, %ld ways to share out the leads%s; usable lead head groups for %ld of them, on %d sets of courses (%.0fs)\n",n,reps.size(),tot,cut?" looked at (some cut short)":"",good,sets,now()-start);fflush(stdout);} }
