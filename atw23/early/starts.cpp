#include <cstdio>
#include <cstdlib>
#include <vector>
#include <array>
#include <map>
#include <bitset>
#include <functional>
#include <algorithm>
#include <string>
#include <fstream>
#include <sstream>
using namespace std; typedef bitset<10080> B;
// Which plans leave every method a choice of start (rows with the treble in 1sts and 2nds place) that is true with all the others?
string ap(string r,const string&pl){ int i=1; if(pl=="x"){for(int k=0;k<8;k+=2)swap(r[k],r[k+1]);return r;} while(i<=8){ if(pl.find(char('0'+i))!=string::npos)i++; else {swap(r[i-1],r[i]);i+=2;} } return r; }
string comp(const string&a,const string&p){string o; for(char c:p)o+=a[c-'1']; return o;}
int main(int c,char**v){ const string ST="53246"; vector<string> LH={"12345678"}; for(int i=0;i<6;i++)LH.push_back(comp(LH.back(),"13527486")); map<string,int> ids; auto id=[&](const string&s){auto z=ids.find(s); if(z!=ids.end())return z->second; int k=ids.size(); ids[s]=k; return k;};
 vector<array<string,3>> dom; vector<string> P={"38","36","34","58","56"}; for(auto&p:P)dom.push_back({"x",p,"x"}); for(auto&p:P)for(auto&q:P)dom.push_back({p,"x",q}); int D=dom.size();
 long n=0,ac=0,sol=0; map<int,long> hist; string l; for(int f=1;f<c;f++){ ifstream g(v[f]); while(getline(g,l)){ n++; istringstream s(l.substr(l.find('|')+1)); string w; vector<vector<B>> rows; vector<vector<char>> ok; while(s>>w&&w!="|"){ int o=w[0]-'a'+1; vector<string> h; for(int p=0;p<7;p++){string k=w.substr(2+p*6,5),q="12345678"; for(int i=0;i<5;i++)q[ST[i]-'1']=k[i]; string x=comp(q,LH[p]); h.push_back(x); h.push_back(ap(comp(x,LH[o]),"12"));} vector<B> rs; vector<char> k; for(auto&d:dom){ B b; for(auto x:h){ b[id(x)]=1; for(auto&pn:d){x=ap(x,pn); b[id(x)]=1;} } rs.push_back(b); k.push_back(b.count()==56);} rows.push_back(rs); ok.push_back(k); }
   int N=rows.size(); vector<vector<vector<unsigned>>> com(N,vector<vector<unsigned>>(D,vector<unsigned>(N,0))); for(int i=0;i<N;i++)for(int a=0;a<D;a++)if(ok[i][a])for(int j=i+1;j<N;j++)for(int b=0;b<D;b++)if(ok[j][b]&&(rows[i][a]&rows[j][b]).none()){com[i][a][j]|=1u<<b;com[j][b][i]|=1u<<a;}
   vector<unsigned> dm(N,0); for(int i=0;i<N;i++)for(int a=0;a<D;a++)if(ok[i][a])dm[i]|=1u<<a; auto prune=[&](vector<unsigned>&d){ for(bool ch=true;ch;){ch=false; for(int i=0;i<N;i++){for(int a=0;a<D;a++)if(d[i]>>a&1)for(int j=0;j<N;j++)if(j!=i&&!(com[i][a][j]&d[j])){d[i]&=~(1u<<a);ch=true;break;} if(!d[i])return false;}} return true; };
   if(!prune(dm)){hist[0]++;continue;} ac++; int tot=0; for(auto x:dm)tot+=__builtin_popcount(x); long nodes=0; bool found=false; function<void(vector<unsigned>)> dfs=[&](vector<unsigned> d){ if(found||++nodes>400)return; int bi=-1,bn=99; for(int i=0;i<N;i++){int k=__builtin_popcount(d[i]); if(k>1&&k<bn){bn=k;bi=i;}} if(bi<0){found=true;return;} for(int a=0;a<D;a++)if(d[bi]>>a&1){auto e=d; e[bi]=1u<<a; if(prune(e))dfs(e); if(found)return;} }; dfs(dm); if(!found)continue; sol++; hist[tot/50*50]++; printf("%d %s\n",tot,l.c_str()); } }
 fprintf(stderr,"plans %ld, still possible after pruning starts %ld, starts can be filled %ld; total choices",n,ac,sol); for(auto&h:hist)fprintf(stderr," %d:%ld",h.first,h.second); fprintf(stderr,"\n"); }
