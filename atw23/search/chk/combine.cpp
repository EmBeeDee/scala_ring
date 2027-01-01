#include <vector>
#include <map>
#include <fstream>
#include <cstdio>
#include <string>
using namespace std; typedef unsigned long long U; vector<U> B; int parts(U s){ int p[60]; for(int i=0;i<60;i++)p[i]=i; auto f=[&](int x){while(p[x]!=x)x=p[x];return x;}; int n=__builtin_popcountll(s);
 for(U q:B) if((q&s)==q){int a=__builtin_ctzll(q);U r=q&(q-1);while(r){int b=__builtin_ctzll(r);r&=r-1;int x=f(a),y=f(b);if(x!=y){p[y]=x;n--;}}} return n;}
void show(const char*t,map<int,long long>&m){printf("%s:",t);int k=0;for(auto&x:m) if(k++<6)printf(" %d parts x%lld",x.first,x.second);puts("");}
int main(){ ifstream f("bobsets.txt"); int a,b,c; while(f>>a>>b>>c)B.push_back(1ULL<<a|1ULL<<b|1ULL<<c); map<int,vector<U>> S; for(int n=6;n<10;n++){ifstream g("all"+to_string(n)+".txt");U x;while(g>>x)S[n].push_back(x);} 
 map<int,int> one; for(int n=6;n<10;n++){map<int,long long> m; for(U s:S[n]) m[parts(s)]++; one[n]=m.begin()->first; show(("one block of "+to_string(n)).c_str(),m);} 
 int T[3][3]={{9,7,7},{9,8,6},{8,8,7}}; for(auto&t:T){ map<int,long long> m; for(U x:S[t[0]]) if(t[0]!=8||t[1]!=8||1) for(U y:S[t[1]]) if(!(x&y)&&(t[0]!=t[1]||x<y)) for(U z:S[t[2]]) if(!((x|y)&z)&&(t[1]!=t[2]||y<z)) m[parts(x|y|z)]++; char n[60]; sprintf(n,"%d+%d+%d all one sign",t[0],t[1],t[2]); show(n,m);
  for(int o=0;o<3;o++){ int p=t[(o+1)%3],q=t[(o+2)%3]; map<int,long long> k; for(U x:S[p]) for(U y:S[q]) if(!(x&y)) k[parts(x|y)+one[t[o]]]++; printf("  %d+%d with %d of the other sign: fewest parts %d, so at least %d singles\n",p,q,t[o],k.begin()->first,2*(k.begin()->first-1)); } } }
