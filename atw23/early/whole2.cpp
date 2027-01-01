#include <cstdio>
#include <cstdlib>
#include <vector>
#include <array>
#include <map>
#include <set>
#include <bitset>
#include <random>
#include <chrono>
#include <functional>
#include <algorithm>
#include <string>
#include <fstream>
#include <sstream>
#include <numeric>
using namespace std; typedef bitset<120> CS; typedef array<int,7> A; struct Tile{vector<A> m; CS cs;};
// 23 methods on 23 whole courses: blocks on positive and negative coursing orders, joined by bobs and singles.
string ap(string r,string pl){ int i=1; while(i<=8){ if(pl.find(char('0'+i))!=string::npos)i++; else {swap(r[i-1],r[i]);i+=2;} } return r; }
string comp(const string&a,const string&p){string o; for(char c:p)o+=a[c-'1']; return o;}
int main(int c,char**v){ double secs=atof(v[1]); mt19937 r(atoi(v[2])); int maxO=atoi(v[3]);
 vector<string> co; map<string,int> ix; string s="23456"; do{ix[s]=co.size();co.push_back(s);}while(next_permutation(s.begin(),s.end()));
 vector<string> LH={"12345678"}; for(int i=0;i<6;i++)LH.push_back(comp(LH.back(),"13527486")); const string ST="53246"; auto head=[&](const string&k){string h="12345678"; for(int i=0;i<5;i++)h[ST[i]-'1']=k[i]; return h;};
 map<string,int> slot; vector<string> row(840); for(int k=0;k<120;k++)for(int p=0;p<7;p++){row[k*7+p]=comp(head(co[k]),LH[p]); slot[row[k*7+p]]=k*7+p;}
 vector<vector<int>> nodes; vector<char> kind; for(int x=0;x<840;x++){ string le=ap(row[x],"12"); auto b=slot.find(ap(le,"14")); if(b!=slot.end()&&b->second%7==x%7){ int y=b->second; auto b2=slot.find(ap(ap(row[y],"12"),"14")); if(b2!=slot.end()&&x<y&&x<b2->second){nodes.push_back({x,y,b2->second});kind.push_back('-');} } auto z=slot.find(ap(le,"1234")); if(z!=slot.end()&&z->second%7==x%7&&x<z->second){nodes.push_back({x,z->second});kind.push_back('s');} }
 vector<CS> nc; for(auto&n:nodes){CS q; for(int x:n)q[x/7]=1; nc.push_back(q);} int nb=0; for(char k:kind)nb+=k=='-'; fprintf(stderr,"bob triples %d single pairs %d\n",nb,(int)kind.size()-nb);
 vector<array<int,120>> rel; for(auto&q:co){array<int,120>a; for(int k=0;k<120;k++){string t; for(char ch:co[k])t+=q[ST.find(ch)]; a[k]=ix[t];} rel.push_back(a);}
 vector<vector<Tile>> pool; for(int i=4;i<c;i++){ vector<Tile> t; ifstream g(v[i]); string l; while(getline(g,l)&&t.size()<6000){ istringstream q(l.substr(l.find('|')+1)); string w; Tile x; while(q>>w){A a; for(int p=0;p<7;p++){a[p]=ix[w.substr(p*6,5)];x.cs[a[p]]=1;} x.m.push_back(a);} t.push_back(x);} pool.push_back(t); }
 auto t0=chrono::steady_clock::now(); auto el=[&]{return chrono::duration<double>(chrono::steady_clock::now()-t0).count();}; const int N=23; long tried=0,con=0,fit=0,good=0; map<int,long> bh; set<string> seen;
 typedef unsigned __int128 W; auto bit=[](int i){return (W)1<<i;}; vector<W> nw; for(auto&q:nc){W w=0; for(int i=0;i<120;i++)if(q[i])w|=bit(i); nw.push_back(w);} vector<int> nk; for(char k:kind)nk.push_back(k=='-'?2:1);
 auto cap=[&](W cs){ W re=cs&(~cs+1); int k=0; vector<int> in; W cov=0; for(size_t i=0;i<nw.size();i++)if((nw[i]&cs)==nw[i]){in.push_back(i);cov|=nw[i];k+=nk[i];} if(cov!=cs)return -1; for(bool g=true;g;){g=false; for(int i:in)if((nw[i]&re)&&(nw[i]&~re)){re|=nw[i];g=true;}} return re==cs?k:-2; };
 struct S7{W cs;int t,q;}; vector<S7> sv; {map<pair<unsigned long long,unsigned long long>,int> z; for(int t=0;t<(int)pool[0].size();t++)for(int q=0;q<120;q++){W w=0; for(int i=0;i<120;i++)if(pool[0][t].cs[i])w|=bit(rel[q][i]); if(z.emplace(make_pair((unsigned long long)(w>>60),(unsigned long long)(w&(((W)1<<60)-1))),1).second)sv.push_back({w,t,q});}}
 struct H{int c,a,b,n;}; vector<H> hits; long pairs=0; while(el()<secs*0.65){ int n=r()%pool[1].size(); W w9=0; for(int i=0;i<120;i++)if(pool[1][n].cs[i])w9|=bit(i); vector<int> f; for(int i=0;i<(int)sv.size();i++)if(!(sv[i].cs&w9))f.push_back(i); 
   // keep the first set only if it touches the nine courses often
   for(int z=0;z<60&&el()<secs*0.65;z++){ int a=f[r()%f.size()]; W u=w9|sv[a].cs; W near=0; for(size_t i=0;i<nw.size();i++)if(nw[i]&u)near|=nw[i]; for(int b:f){ if(sv[b].cs&u)continue; if(sv[b].cs&~near&&__builtin_popcountll((unsigned long long)(sv[b].cs&~near))+__builtin_popcountll((unsigned long long)((sv[b].cs&~near)>>64))>2)continue; pairs++; int k=cap(u|sv[b].cs); if(k>=22)hits.push_back({k,a,b,n}); } } }
 sort(hits.begin(),hits.end(),[](const H&a,const H&b){return a.c>b.c;}); fprintf(stderr,"complete sets %d, combinations %.1fM, joinable with enough calls %ld, most joining power %d (22 needed)\n",(int)sv.size(),pairs/1e6,(long)hits.size(),hits.empty()?0:hits[0].c); if(hits.empty())return 0;
 for(size_t hi=0;el()<secs;hi=(hi+1)%hits.size()){ auto&h=hits[hi]; vector<A> M; for(auto a:pool[1][h.n].m)M.push_back(a); vector<vector<int>> uu; for(int k:{h.a,h.b}){ auto&t=pool[0][sv[k].t]; vector<int> u; for(auto a:t.m){for(int&x:a)x=rel[sv[k].q][x]; M.push_back(a);} int c0=M[M.size()-7][0]; for(int z=0;z<7;z++)for(int p=0;p<7;p++)if(M[M.size()-7+z][p]==c0)u.push_back(p); uu.push_back(u);} W cs9=0; CS cs; for(auto&a:M)for(int x:a)cs[x]=1; (void)cs9; vector<int> av; for(size_t i=0;i<nodes.size();i++)if((nc[i]&cs)==nc[i])av.push_back(i); tried++; con++;
  for(int rep=0;rep<12;rep++){ vector<int> o(N,0),cnt(7,0); bool ok=true; for(int z=0;z<2&&ok;z++){ ok=false; for(int g=0;g<40&&!ok;g++){ vector<int> cy(7),d(7); iota(cy.begin(),cy.end(),0); shuffle(cy.begin(),cy.end(),r); vector<int> c2=cnt; for(int k=0;k<7;k++){d[cy[k]]=((cy[(k+1)%7]-cy[k])%7+7)%7; c2[d[cy[k]]]++;} ok=*max_element(c2.begin(),c2.end())<=maxO; if(ok){cnt=c2; for(int k=0;k<7;k++)o[9+7*z+k]=d[uu[z][k]];} } } if(!ok)continue;
   vector<char> w(840,0); long nd=0; bool g=false; vector<int> ord(9); iota(ord.begin(),ord.end(),0); shuffle(ord.begin(),ord.end(),r);
   function<void(int)> as=[&](int k){ if(g||++nd>3000)return; if(k==9){g=true;return;} int bm=-1,bc=99; vector<int> bo; for(int m:ord)if(!o[m]){ vector<int> can; for(int x=1;x<7;x++)if(cnt[x]<maxO){ bool y=true; for(int p=0;p<7&&y;p++)if(w[M[m][p]*7+(p+x)%7])y=false; if(y)can.push_back(x);} if((int)can.size()<bc){bc=can.size();bm=m;bo=can;if(!bc)return;} }
     shuffle(bo.begin(),bo.end(),r); for(int x:bo){ o[bm]=x;cnt[x]++; for(int p=0;p<7;p++)w[M[bm][p]*7+(p+x)%7]=1; as(k+1); if(g)return; for(int p=0;p<7;p++)w[M[bm][p]*7+(p+x)%7]=0; o[bm]=0;cnt[x]--; } }; as(0); if(!g)continue; fit++;
   vector<int> me(840,-1),nx(840,-1),mp(840); iota(mp.begin(),mp.end(),0); bool clash=false; for(int m=0;m<N;m++)for(int p=0;p<7;p++){int s=M[m][p]*7+p; if(me[s]>=0)clash=true; me[s]=m; nx[s]=M[m][p]*7+(p+o[m])%7;} {vector<char> z(840,0); for(int m=0;m<N;m++)for(int p=0;p<7;p++){int e=M[m][p]*7+(p+o[m])%7; if(z[e]++)clash=true;}} if(clash){bh[-1]++;continue;} vector<int> us; for(int s=0;s<840;s++)if(me[s]>=0)us.push_back(s);
   vector<char> on(nodes.size(),0),busy(840,0); auto cyc=[&]{static vector<char> vis; vis.assign(840,0); int n=0; for(int s:us)if(!vis[s]){n++; int x=s; while(!vis[x]){vis[x]=1;x=mp[nx[x]];}} return n;}; auto flip=[&](int i){ auto&n=nodes[i]; if(on[i]){on[i]=0; for(int x:n){mp[x]=x;busy[x]=0;} return true;} for(int x:n)if(busy[x])return false; on[i]=1; for(size_t k=0;k<n.size();k++){mp[n[k]]=n[(k+1)%n.size()];busy[n[k]]=1;} return true; };
   int cur=cyc(); for(int it=0;it<1500&&cur>1;it++){int i=av[r()%av.size()]; if(!flip(i))continue; int y=cyc(); if(y<=cur||r()%25==0)cur=y; else flip(i);} bh[cur]++; if(cur>1)continue; good++;
   for(int z=0;z<3;z++)for(int i:av)if(on[i]){flip(i); if(cyc()>1)flip(i);} int st=us[0]; string tour; int x=st,com=0,b=0,sg=0; vector<char> cl(840,0); for(int i:av)if(on[i])for(int y:nodes[i])cl[y]=kind[i]; do{ int y=mp[nx[x]]; tour+=char('A'+me[x]); char k=cl[nx[x]]; if(k){tour+=k; (k=='-'?b:sg)++;} if(me[y]!=me[x])com++; x=y;}while(x!=st);
   int same=0,ng=0; for(int k=1;k<7;k++)ng+=cnt[k]>0; for(auto&a:M){map<int,int> q; for(int x:a)same=max(same,++q[x]);}
   printf("PLAN com %d calls %d bobs %d singles %d groups %d same %d neg %d start %s:0 | ",com,b+sg,b,sg,ng,same,(int)[&]{int k=0; for(int i=0;i<120;i++)if(cs[i]){int inv=0; for(int a=0;a<5;a++)for(int d=a+1;d<5;d++)inv+=(ST.find(co[i][a])>ST.find(co[i][d])); k+=inv&1;} return k;}(),co[st/7].c_str()); for(int m=0;m<N;m++){printf("%c:",'a'+o[m]-1); for(int p=0;p<7;p++)printf("%s%s",p?",":"",co[M[m][p]].c_str()); printf(" ");} printf("| %s\n",tour.c_str()); } }
 fprintf(stderr,"%s..: disjoint groups %ld, joinable %ld, lead head groups fitted %ld, ONE ROUND BLOCK %ld; blocks left",v[4],tried,con,fit,good); int k=0; for(auto&b:bh)if(k++<8)fprintf(stderr," %d:%ld",b.first,b.second); fprintf(stderr,"\n"); }
