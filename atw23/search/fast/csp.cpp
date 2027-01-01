// csp DIR SECONDS WANT: chooses sharing-out, lead head group and opening for every method at once, so that all the openings are true together
#include <algorithm>
#include <array>
#include <bitset>
#include <chrono>
#include <cstdio>
#include <fstream>
#include <functional>
#include <map>
#include <random>
#include <set>
#include <sstream>
#include <string>
#include <vector>
using namespace std; typedef bitset<10080> BS; static string ap(const string&r,const string&p){string o(8,' ');for(int i=0;i<8;i++)o[i]=r[p[i]-'1'];return o;}
struct V{int g,o;BS b;vector<int> to;}; struct Pl{int b;vector<int> cell;vector<V> v;};
int main(int argc,char**argv){ string d=argv[1]; double secs=atof(argv[2]); int want=atoi(argv[3]); auto t0=chrono::steady_clock::now(); auto now=[&]{return chrono::duration<double>(chrono::steady_clock::now()-t0).count();}; mt19937 rn(argc>4?atoi(argv[4]):1);
 vector<array<string,3>> op; {ifstream f("openings.txt");array<string,3> o;while(f>>o[0]>>o[1]>>o[2])op.push_back(o);} string H="13527486",P12="12436587"; vector<string> PL{"12345678"};for(int i=0;i<6;i++)PL.push_back(ap(PL.back(),H)); map<string,int> id,cid; auto num=[&](const string&r){return id.emplace(r,(int)id.size()).first->second;};
 vector<Pl> P; int NB=0; {ifstream f(d+"/table.in");string l;while(getline(f,l)){stringstream s(l);int b,g;string h;s>>b>>g;NB=max(NB,b+1);vector<string> lh,hs;while(s>>h){lh.push_back(h);hs.push_back(h);hs.push_back(ap(ap(h,PL[g]),P12));} if(g==1){Pl p;p.b=b;for(int i=0;i<7;i++){string r=lh[i];while(!(r[6]=='7'&&r[7]=='8'))r=ap(r,H);p.cell.push_back(cid.emplace(r,(int)cid.size()).first->second*7+i);}P.push_back(p);} Pl&p=P.back(); vector<int> to;for(int c:p.cell)to.push_back(c/7*7+(c%7+g)%7); for(int o=0;o<(int)op.size();o++){V x;x.g=g;x.o=o;x.to=to;bool ok=true;for(auto&r0:hs){string r=r0;for(int i=0;i<4&&ok;i++){int n=num(r);if(x.b[n])ok=false;x.b[n]=1;if(i<3)r=ap(r,op[o][i]);}if(!ok)break;}if(ok)p.v.push_back(x);}}}
 vector<vector<vector<int>>> til(NB); for(int B=0;B<NB;B++){ set<int> cells;vector<int> ids;for(int i=0;i<(int)P.size();i++)if(P[i].b==B){ids.push_back(i);for(int c:P[i].cell)cells.insert(c);} set<int> used;vector<int> ch; function<void()> go=[&]{int bc=-1;for(int c:cells)if(!used.count(c)){bc=c;break;}if(bc<0){til[B].push_back(ch);return;}for(int i:ids){bool h=false,ok=true;for(int c:P[i].cell){h|=c==bc;ok&=!used.count(c);}if(!h||!ok)continue;for(int c:P[i].cell)used.insert(c);ch.push_back(i);go();ch.pop_back();for(int c:P[i].cell)used.erase(c);}}; go(); }
 long combos=1;printf("sharings-out:");for(auto&t:til){printf(" %zu",t.size());combos*=t.size();} puts(""); int found=0,dead=0,open_=0,tried=0; vector<int> order(combos);for(int i=0;i<combos;i++)order[i]=i;shuffle(order.begin(),order.end(),rn); FILE*out=fopen((d+"/csp.txt").c_str(),"w");
 for(int z:order){ if(now()>secs||found>=want)break; tried++; vector<int> e;int q=z;for(auto&t:til){for(int i:t[q%t.size()])e.push_back(i);q/=t.size();} int N=e.size(); set<int> all;for(int i:e)for(int c:P[i].cell)all.insert(c); vector<vector<int>> dom(N); for(int i=0;i<N;i++)for(int k=0;k<(int)P[e[i]].v.size();k++){bool ok=true;for(int c:P[e[i]].v[k].to)ok&=all.count(c)>0;if(ok)dom[i].push_back(k);}
  auto fits=[&](const V&a,const V&b){ for(int x:a.to)for(int y:b.to)if(x==y)return false; return (a.b&b.b).none(); };
  // compatibility of every pair of choices, worked out once
  vector<int> off(N+1,0);for(int i=0;i<N;i++)off[i+1]=off[i]+dom[i].size(); int M=off[N],W=(M+63)/64; vector<uint64_t> C((size_t)M*W,0); vector<const V*> val(M);for(int i=0;i<N;i++)for(size_t k=0;k<dom[i].size();k++)val[off[i]+k]=&P[e[i]].v[dom[i][k]]; for(int i=0;i<N;i++)for(int j=i+1;j<N;j++)for(int a=off[i];a<off[i+1];a++)for(int b=off[j];b<off[j+1];b++)if(fits(*val[a],*val[b])){C[(size_t)a*W+b/64]|=1ULL<<(b&63);C[(size_t)b*W+a/64]|=1ULL<<(a&63);}
  vector<vector<uint64_t>> mask(N,vector<uint64_t>(W,0));for(int i=0;i<N;i++)for(int a=off[i];a<off[i+1];a++)mask[i][a/64]|=1ULL<<(a&63); typedef vector<uint64_t> L; auto cnt=[&](const L&l,int i){int c=0;for(int w=off[i]/64;w<=(off[i+1]-1)/64&&w<W;w++)c+=__builtin_popcountll(l[w]&mask[i][w]);return c;};
  auto prune=[&](L&l){for(bool g=true;g;){g=false;for(int i=0;i<N;i++){int left=0;for(int a=off[i];a<off[i+1];a++)if(l[a/64]>>(a&63)&1){bool ok=true;for(int j=0;j<N&&ok;j++)if(j!=i){bool any=false;for(int w=off[j]/64;w<=(off[j+1]-1)/64&&!any;w++)any=(C[(size_t)a*W+w]&l[w]&mask[j][w])!=0;ok=any;}if(ok)left++;else{l[a/64]&=~(1ULL<<(a&63));g=true;}}if(!left)return false;}}return true;};
  L l(W,0);for(int a=0;a<M;a++)l[a/64]|=1ULL<<(a&63); if(!prune(l)){dead++;continue;} long nodes=0;bool done=false; function<void(L)> go=[&](L l){ if(done||++nodes>2000||now()>secs)return; int b=-1,bn=1e9;for(int i=0;i<N;i++){int c=cnt(l,i);if(c>1&&c<bn){bn=c;b=i;}} if(b<0){ map<int,int> gr;map<pair<int,int>,int> st;map<int,int> g;vector<const V*> ch(N);for(int i=0;i<N;i++)for(int a=off[i];a<off[i+1];a++)if(l[a/64]>>(a&63)&1)ch[i]=val[a]; map<int,int> at;for(int i=0;i<N;i++){if(++gr[ch[i]->g]>6)return;for(int c:P[e[i]].cell)at[c]=ch[i]->g;} map<int,int> size;for(auto&c:at)size[c.first/7]++; for(auto&c:size){int s=0;while(!at.count(c.first*7+s))s++;int q=s,n=0;do{q=(q+at[c.first*7+q])%7;n++;}while(q!=s);if(n!=c.second)return;} fprintf(out,"0 0");for(int i=0;i<N;i++)fprintf(out," %d:%d",e[i],ch[i]->g);fprintf(out,"\\n");fflush(out);done=true;found++;return;}
   vector<int> a;for(int x=off[b];x<off[b+1];x++)if(l[x/64]>>(x&63)&1)a.push_back(x);shuffle(a.begin(),a.end(),rn);for(int x:a){L m=l;for(int y:a)if(y!=x)m[y/64]&=~(1ULL<<(y&63));if(prune(m))go(m);if(done)return;} }; go(l); if(!done){ if(nodes>2000||now()>secs)open_++;else dead++; } }
 printf("%s: %ld ways to share out the leads, %d tried: %d work, %d impossible, %d undecided (%.0fs)\n",d.c_str(),combos,tried,found,dead,open_,now()); }
