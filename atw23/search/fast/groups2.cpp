// groups2 TILE LIMIT: every way to give lead head groups 1 to 6 to a sharing-out, up to LIMIT, as one digit a method
#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <fstream>
#include <functional>
#include <sstream>
#include <string>
#include <vector>
using namespace std;
int main(int argc,char**argv){ ifstream f(argv[1]); long lim=atol(argv[2]); string line; int row=0; while(getline(f,line)){ stringstream s(line.substr(0,line.find('|'))); vector<vector<int>> m; string w; while(s>>w){ vector<int> v; stringstream g(w); string x; while(getline(g,x,',')) v.push_back(atoi(x.c_str())); m.push_back(v); } int K=m.size(),at[60][7]; for(int i=0;i<K;i++) for(int l=0;l<7;l++) at[m[i][l]][l]=i; vector<int> ord{0}; vector<char> in(K,0); in[0]=1; while((int)ord.size()<K){ int bi=-1,bv=-1; for(int i=0;i<K;i++) if(!in[i]){ int v=0; for(int c:m[i]) for(int l=0;l<7;l++) v+=in[at[c][l]]; if(v>bv){ bv=v; bi=i; } } ord.push_back(bi); in[bi]=1; }
  vector<int> g(K,0); long n=0,nd=0; function<void(int)> go=[&](int k){ if(n>=lim) return; nd++; if(k==K){ n++; printf("%d ",row); for(int v:g) printf("%d",v); printf("\n"); return; } int i=ord[k]; for(int v=1;v<7;v++){ g[i]=v; bool ok=true; for(int c:m[i]){ int to[7],u=0; for(int l=0;l<7;l++){ int q=g[at[c][l]]; to[l]=-1; if(q){ to[l]=(l+q)%7; if(u>>to[l]&1) ok=false; u|=1<<to[l]; } } for(int l=0;l<7&&ok;l++){ int x=l,z=0; do{ x=to[x]; z++; }while(x>=0&&x!=l); if(x==l&&z<7) ok=false; } if(!ok) break; } if(ok) go(k+1); g[i]=0; } }; go(0); fprintf(stderr,"row %d: %ld ways, %ld steps\n",row,n,nd); row++; } }
