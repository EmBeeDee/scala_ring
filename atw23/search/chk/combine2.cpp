#include <vector>
#include <map>
#include <fstream>
#include <cstdio>
#include <string>
using namespace std; typedef unsigned long long U; vector<U> B; int parts(U s){ int p[60]; for(int i=0;i<60;i++)p[i]=i; auto f=[&](int x){while(p[x]!=x)x=p[x];return x;}; int n=__builtin_popcountll(s);
 for(U q:B) if((q&s)==q){int a=__builtin_ctzll(q);U r=q&(q-1);while(r){int b=__builtin_ctzll(r);r&=r-1;int x=f(a),y=f(b);if(x!=y){p[y]=x;n--;}}} return n;}
int main(){ ifstream f("bobsets.txt"); int a,b,c; while(f>>a>>b>>c)B.push_back(1ULL<<a|1ULL<<b|1ULL<<c); map<int,vector<U>> S; for(int n=6;n<12;n++){ifstream g("all"+to_string(n)+".txt");U x;int w;while(g>>x)S[n].push_back(x);} 
 map<int,int> one; for(int n=6;n<12;n++){map<int,int> m; for(U s:S[n]) m[parts(s)]++; one[n]=m.begin()->first; printf("one block of %d, separate parts after bobs:",n); for(auto&x:m) printf(" %d x%d",x.first,x.second); puts("");}
 int T[6][3]={{9,7,7},{9,8,6},{8,8,7},{10,7,6},{11,6,6},{11,11,1}}; for(int q=0;q<5;q++){ int*t=T[q]; map<int,long long> m; U ex=0; for(U x:S[t[0]]) for(U y:S[t[1]]) if(!(x&y)&&(t[0]!=t[1]||x<y)) for(U z:S[t[2]]) if(!((x|y)&z)&&(t[1]!=t[2]||y<z)){ int p=parts(x|y|z); if(m.empty()||p<m.begin()->first) ex=x|y|z; m[p]++; } printf("%d+%d+%d all one sign: ",t[0],t[1],t[2]); int k=0; for(auto&x:m) if(k++<4) printf(" %d parts x%lld",x.first,x.second); 
  int mn=99; for(int o=0;o<3;o++){ int p=t[(o+1)%3],r=t[(o+2)%3]; int best=99; for(U x:S[p]) for(U y:S[r]) if(!(x&y)) best=min(best,parts(x|y)); if(best+one[t[o]]<mn) mn=best+one[t[o]]; } printf("; with both signs at least %d singles\n",2*(mn-1)); (void)ex; } }
