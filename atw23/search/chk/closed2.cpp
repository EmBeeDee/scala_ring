// closed N SECONDS: looks for N methods which ring every lead of N courses exactly once, no method keeping to one course
#include <vector>
#include <set>
#include <map>
#include <array>
#include <chrono>
#include <fstream>
#include <cstdio>
#include <cstdlib>
#include <cstring>
using namespace std; typedef unsigned long long U; struct M{unsigned char c[7];U m;}; vector<M> P; int N; long long nodes=0,found=0; map<U,int> sets; chrono::steady_clock::time_point te; bool cut=false;
bool closedSub(vector<const M*>&ch){ // true if some smaller group of the methods is closed on its own
  int n=ch.size(); vector<int> id(n,-1); U seen=ch[0]->m; bool ch2=true; vector<bool> in(n); in[0]=true; while(ch2){ch2=false; for(int i=0;i<n;i++) if(!in[i]&&(ch[i]->m&seen)){in[i]=true;seen|=ch[i]->m;ch2=true;}} for(int i=0;i<n;i++) if(!in[i]) return true; return false;}
void go(vector<const M*>&ch,array<U,7>&used,U cs,vector<const M*>&av){ if((++nodes&1023)==0&&chrono::steady_clock::now()>te){cut=true;} if(cut) return;
  if((int)ch.size()==N){ if(!closedSub(ch)){found++; int w=0; for(auto p:ch){int k[60]={0}; for(int l=0;l<7;l++) w=max(w,++k[p->c[l]]);} auto it=sets.find(cs); if(it==sets.end()||it->second>w) sets[cs]=w;} return; }
  vector<const M*> f; static thread_local int cnt[60][7]; memset(cnt,0,sizeof cnt);
  for(auto p:av){ if(__builtin_popcountll(cs|p->m)>N) continue; bool ok=true; for(int l=0;l<7&&ok;l++) ok=!(used[l]>>p->c[l]&1); if(!ok) continue; f.push_back(p); for(int l=0;l<7;l++) cnt[p->c[l]][l]++; }
  int bc=-1,bl=-1,b=1<<30; for(int c=0;c<60;c++) if(cs>>c&1) for(int l=0;l<7;l++) if(!(used[l]>>c&1)&&cnt[c][l]<b){b=cnt[c][l];bc=c;bl=l;}
  if(bc<0||b==0) return;
  for(auto p:f) if(p->c[bl]==bc){ for(int l=0;l<7;l++) used[l]|=1ULL<<p->c[l]; ch.push_back(p); go(ch,used,cs|p->m,f); ch.pop_back(); for(int l=0;l<7;l++) used[l]&=~(1ULL<<p->c[l]); if(cut) return; } }
int main(int a,char**v){ N=atoi(v[1]); double s=atof(v[2]); te=chrono::steady_clock::now()+chrono::milliseconds((int)(s*1000)); ifstream in("placements.txt"); int x; while(in>>x){M m; m.m=0; m.c[0]=x; m.m|=1ULL<<x; for(int i=1;i<7;i++){in>>x;m.c[i]=x;m.m|=1ULL<<x;} P.push_back(m);} 
  vector<const M*> av; for(auto&p:P) av.push_back(&p); vector<const M*> ch; array<U,7> u{}; // the first course can be any by relabelling, so fix the one rung at lead 0 of some method
  U start=1; go(ch,u,start,av); if(a>3){FILE*f=fopen(v[3],"w"); for(auto&p:sets) fprintf(f,"%llu %d\n",p.first,p.second); fclose(f);} printf("size %d: %s, %lld blocks on %zu course sets holding the first course, %lld nodes\n",N,cut?"stopped early":"complete",found,sets.size(),nodes); }
