// Finds the most musical ways to tile the blocks and give out lead head groups, from table.in and table.out
#include <vector>
#include <map>
#include <set>
#include <string>
#include <fstream>
#include <sstream>
#include <iostream>
#include <cstdio>
#include <algorithm>
#include <array>
#include <functional>
#include <cmath>
using namespace std; struct T{int b;string h[7];int c[7];vector<float> v[7];int n[7];}; vector<T> P; int R=46;
struct Sol{ vector<int> p,g; vector<float> v; };
int main(int argc,char**argv){ int minN=argc>1?atoi(argv[1]):3000; ifstream a("table.in"),b("table.out"); string l,m; map<string,int> cid[3]; map<string,pair<int,int>> cell[3]; int k=0; while(getline(a,l)&&getline(b,m)){ stringstream s(l),t(m); int bl,g; s>>bl>>g; if(k%6==0){T x;x.b=bl;for(auto&h:x.h)s>>h;P.push_back(x);} T&x=P.back(); t>>x.n[g]; float f; while(t>>f)x.v[g].push_back(f); k++; }
 // courses of each placement: a course is known by its course head, found from any lead by undoing plain leads
 string H="13527486"; auto next=[&](const string&r){string o(8,' ');for(int i=0;i<8;i++)o[i]=r[H[i]-'1'];return o;}; for(auto&x:P)for(int i=0;i<7;i++){string r=x.h[i];int d=0;while(!(r[6]=='7'&&r[7]=='8')){r=next(r);d++;} auto it=cid[x.b].emplace(r,(int)cid[x.b].size()).first;x.c[i]=it->second; }
 vector<Sol> S[3]; for(int B=0;B<3;B++){ vector<int> id; for(int i=0;i<(int)P.size();i++)if(P[i].b==B)id.push_back(i); int n=cid[B].size(); vector<vector<int>> tl; vector<int> ch; vector<array<bool,7>> used(n); for(auto&u:used)u.fill(false);
  function<void()> til=[&]{ if((int)ch.size()==n){auto c=ch;sort(c.begin(),c.end());tl.push_back(c);return;} int bc=-1,bl=0,bn=1e9; for(int c=0;c<n;c++)for(int q=0;q<7;q++)if(!used[c][q]){int z=0;for(int i:id)if(P[i].c[q]==c){bool ok=true;for(int j=0;j<7&&ok;j++)ok=!used[P[i].c[j]][j];z+=ok;}if(z<bn){bn=z;bc=c;bl=q;}} if(!bn)return; for(int i:id)if(P[i].c[bl]==bc){bool ok=true;for(int j=0;j<7&&ok;j++)ok=!used[P[i].c[j]][j];if(!ok)continue;for(int j=0;j<7;j++)used[P[i].c[j]][j]=true;ch.push_back(i);til();ch.pop_back();for(int j=0;j<7;j++)used[P[i].c[j]][j]=false;} };
  til(); long asg=0; vector<vector<Sol>> top(R); 
  for(auto&t:tl){ vector<int> at(n*7); for(int i=0;i<n;i++)for(int j=0;j<7;j++)at[P[t[i]].c[j]*7+j]=i; vector<int> g(n,0); vector<uint8_t> to(n,0); function<void(int)> go=[&](int i){ if(i==n){ for(int c=0;c<n;c++){int q=0,z=0;do{q=(q+g[at[c*7+q]])%7;z++;}while(q);if(z!=7)return;} int cnt[7]={0};for(int x:g)if(++cnt[x]>5)return; asg++; for(int s=0;s<R;s++){float v=0;for(int j=0;j<n;j++)v+=P[t[j]].v[g[j]][s]; auto&H2=top[s]; if((int)H2.size()<40||v>H2.back().v[0]){Sol z;z.p=t;z.g=g;z.v={v};H2.insert(upper_bound(H2.begin(),H2.end(),z,[](const Sol&a,const Sol&b){return a.v[0]>b.v[0];}),z);if(H2.size()>40)H2.pop_back();}} return; }
     for(int o=1;o<7;o++){ if(P[t[i]].n[o]<minN)continue; bool ok=true; int j=0; for(;j<7;j++){int c=P[t[i]].c[j],q=(j+o)%7;if(to[c]>>q&1){ok=false;break;}to[c]|=1<<q;} if(ok){g[i]=o;go(i+1);} while(--j>=0)to[P[t[i]].c[j]]&=~(1<<((j+o)%7)); } }; go(0); }
  printf("block %d: %zu ways to share out the leads, %ld with groups\n",B,tl.size(),asg); 
  for(int s=0;s<R;s++)for(auto&z:top[s]){Sol q=z;q.v={z.v[0],(float)s};S[B].push_back(q);} }
 struct W{float v;int s;const Sol*z[3];}; vector<W> w; for(int s=0;s<R;s++){ vector<const Sol*> x[3]; for(int B=0;B<3;B++)for(auto&z:S[B])if((int)z.v[1]==s)x[B].push_back(&z); if(x[0].empty()||x[1].empty()||x[2].empty()) continue; float bs=0; for(auto*p:x[0])for(auto*q:x[1])for(auto*r:x[2]){ int cnt[7]={0};for(auto*y:{p,q,r})for(int o:y->g)cnt[o]++;int mx=0,kinds=0;for(int c:cnt){mx=max(mx,c);kinds+=c>0;}if(mx>6||kinds<5)continue;W y;y.v=p->v[0]+q->v[0]+r->v[0];y.s=s;y.z[0]=p;y.z[1]=q;y.z[2]=r;bs=max(bs,y.v);w.push_back(y);} printf("%d%s:%.0f ",s%23,s>=23?"b":"",bs); } puts(""); sort(w.begin(),w.end(),[](const W&a,const W&b){return a.v>b.v;}); FILE*f=fopen("best.txt","w"); map<string,int> seen; int out=0; for(auto&y:w){ string key; for(auto*z:y.z)for(int p:z->p)key+=char(33+p%90); /* vary the sharing-out as well as the groups */ if(seen[key+char(33+y.s)]++>1)continue; fprintf(f,"%.1f %d",y.v,y.s);for(auto*z:y.z)for(int i=0;i<(int)z->p.size();i++)fprintf(f," %d:%d",z->p[i],z->g[i]);fprintf(f,"\n");if(++out>=6000)break;} fclose(f); printf("best %.1f, last kept %.1f\n",w.empty()?0:w[0].v,w.empty()?0:w[min<size_t>(5999,w.size()-1)].v); }
