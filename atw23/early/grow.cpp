#include <cstdio>
#include <cstdlib>
#include <vector>
#include <array>
#include <map>
#include <bitset>
#include <random>
#include <chrono>
#include <functional>
#include <algorithm>
#include <string>
#include <fstream>
using namespace std; typedef bitset<420> B; typedef unsigned long long U;
// Grow methods and coursing orders together until N methods exactly fill N whole courses.
int main(int c,char**v){ int secs=atoi(v[1]); mt19937 r(atoi(v[2])); int N=atoi(v[3]), maxSame=atoi(v[4]); long lim=atol(v[5]); int minMusic=c>6?atoi(v[6]):0;
 ifstream f("place60.txt"); int P,T; f>>P>>T; vector<string> co(60); for(auto&x:co)f>>x; vector<array<int,7>> pl; for(int i=0;i<P;i++){array<int,7>a; for(int&x:a)f>>x; map<int,int> m; int k=0; for(int x:a)k=max(k,++m[x]); if(k<=maxSame)pl.push_back(a);} P=pl.size();
 vector<B> bs(P); vector<U> cm(P,0); vector<vector<int>> by(420); for(int j=0;j<P;j++)for(int p=0;p<7;p++){int s=pl[j][p]*7+p; bs[j][s]=1; cm[j]|=1ull<<pl[j][p]; by[s].push_back(j);}
 auto t0=chrono::steady_clock::now(); auto el=[&]{return chrono::duration<double>(chrono::steady_clock::now()-t0).count();}; map<int,long> hist; long runs=0,sols=0;
 while(el()<secs){ runs++; long nodes=0; int deep=0; vector<int> ch; bool done=false;
  function<void(const B&,U,const vector<int>&)> dfs=[&](const B&u,U cs,const vector<int>&al){ if(done||++nodes>lim)return; deep=max(deep,(int)ch.size()); int nc=__builtin_popcountll(cs);
    if((int)ch.size()==N){ if(nc==N){done=true;sols++;printf("GROW %d |",maxSame);for(int j:ch){printf(" ");for(int p=0;p<7;p++)printf("%s%s",p?",":"",co[pl[j][p]].c_str());}puts("");fflush(stdout);} return; }
    // methods still possible: no slot reused and not too many courses opened
    vector<int> a2; a2.reserve(al.size()); vector<int> k(420,0); for(int j:al) if((bs[j]&u).none()&&__builtin_popcountll(cs|cm[j])<=N){a2.push_back(j); for(int p=0;p<7;p++)k[pl[j][p]*7+p]++;}
    int bi=-1,bn=1e9; for(int o=0;o<60;o++)if(cs>>o&1)for(int p=0;p<7;p++){int s=o*7+p; if(!u[s]&&k[s]<bn){bn=k[s];bi=s;}} if(bi<0||!bn)return;
    vector<pair<int,int>> op; for(int j:a2)if(bs[j][bi])op.push_back({__builtin_popcountll(cm[j]&~cs)*4+(int)(r()%6),j}); sort(op.begin(),op.end());
    for(auto&q:op){int j=q.second; ch.push_back(j); dfs(u|bs[j],cs|cm[j],a2); ch.pop_back(); if(done||nodes>lim)return;} };
  int j=r()%P; ch.push_back(j); vector<int> all(P); for(int i=0;i<P;i++)all[i]=i; dfs(bs[j],cm[j],all); hist[deep]++; }
 fprintf(stderr,"N %d same<=%d methods available %d: runs %ld solutions %ld; depth",N,maxSame,P,runs,sols); for(auto&h:hist)fprintf(stderr," %d:%ld",h.first,h.second); fprintf(stderr,"\n"); }
