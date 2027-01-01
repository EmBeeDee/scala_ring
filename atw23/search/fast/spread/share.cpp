// share PLAN SAME CAP OUT: every way to share out the leads of the plan's whole courses between 23 methods, and for those where no method has more than SAME leads in one course, every choice of lead head groups (up to CAP for each sharing).
// OUT gets one line for each: largest group, number of groups, leads which could follow another of the same method, cycles, sizes, then course:position lists and groups
#include <algorithm>
#include <array>
#include <bitset>
#include <fstream>
#include <iostream>
#include <map>
#include <set>
#include <sstream>
#include <vector>
using namespace std; typedef bitset<161> B; typedef array<int,8> Row;
static int PLH[7][8]; static vector<array<int,8>> C; static vector<array<int,7>> ways; static vector<B> wm; static vector<int> at[161];
static long covers=0,bySame[8],kept=0,capped=0,nsol=0; static int SAME; static long CAP; static ofstream out; static map<vector<int>,array<long,3>> T;
static int own[23][8]; static vector<int> got;
static void grow(int k,array<int,7>&w,vector<uint64_t>&used){ if(k==7){ B b; for(int q=0;q<7;q++) b[w[q]*7+q]=1; for(int q=0;q<7;q++) at[w[q]*7+q].push_back(ways.size()); ways.push_back(w); wm.push_back(b); return; }
  for(int c=0;c<23;c++){ uint64_t m=0; for(int p=0;p<8;p++){ int b=C[c][PLH[k][p]]; if(b) m|=1ULL<<(b*8+p); } if(m&used[k]) continue; w[k]=c; used[k+1]=used[k]|m; grow(k+1,w,used); } }
static vector<array<B,7>> tm; static array<int,23> g; static long here;
static void record(const vector<int>&cv){ nsol++; here++; array<int,7> n{}; for(int x:g) n[x]++; vector<int> s; for(int k=1;k<7;k++) if(n[k]) s.push_back(n[k]); sort(s.rbegin(),s.rend());
  vector<int> nx(161),who(161); for(int i=0;i<23;i++) for(int k=0;k<7;k++){ int l=ways[cv[i]][k]*7+k; who[l]=i; nx[l]=ways[cv[i]][k]*7+(k+g[i])%7; }
  int self=0,cyc=0; for(int l=0;l<161;l++) self+=who[nx[l]]==who[l]; B seen; for(int l=0;l<161;l++) if(!seen[l]){ cyc++; for(int x=l;!seen[x];x=nx[x]) seen[x]=1; }
  auto&t=T[s]; if(!t[0]){ t[1]=999; t[2]=999; } t[0]++; t[1]=min<long>(t[1],self); t[2]=min<long>(t[2],cyc);
  out<<s[0]<<' '<<s.size()<<' '<<self<<' '<<cyc<<' '; for(size_t i=0;i<s.size();i++) out<<(i?"+":"")<<s[i]; for(int i=0;i<23;i++){ out<<' '<<g[i]<<':'; for(int k=0;k<7;k++) out<<(k?",":"")<<ways[cv[i]][k]; } out<<'\n'; }
static void orders(int done,const B&taken,const vector<int>&cv){ if(here>=CAP) return; if(done==(1<<23)-1){ record(cv); return; }
  int bi=-1,bn=99; for(int i=0;i<23;i++) if(!(done>>i&1)){ int n=0; for(int k=1;k<7;k++) n+=(tm[i][k]&taken).none(); if(n<bn){ bn=n; bi=i; } } if(!bn) return;
  for(int k=1;k<7;k++) if((tm[bi][k]&taken).none()){ g[bi]=k; orders(done|1<<bi,taken|tm[bi][k],cv); } }
static void full(){ covers++; int mx=0; for(int w:got){ int n[23]={0}; for(int c:ways[w]) mx=max(mx,++n[c]); } bySame[mx]++; if(mx>SAME) return; kept++;
  tm.assign(23,{}); for(int i=0;i<23;i++) for(int o=1;o<7;o++) for(int k=0;k<7;k++) tm[i][o][ways[got[i]][k]*7+(k+o)%7]=1; here=0; orders(0,B(),got); capped+=here>=CAP; }
static void cover(const B&left){ if(left.none()){ full(); return; } int bx=-1,bn=1<<30; for(int x=0;x<161;x++) if(left[x]){ int n=0; for(int w:at[x]) n+=(wm[w]&~left).none(); if(n<bn){ bn=n; bx=x; if(!n) return; } }
  for(int w:at[bx]) if((wm[w]&~left).none()){ got.push_back(w); cover(left&~wm[w]); got.pop_back(); } }
int main(int argc,char**argv){ SAME=atoi(argv[2]); CAP=atol(argv[3]); out.open(argv[4]); string H="13527486"; for(int i=0;i<8;i++) PLH[0][i]=i; for(int k=1;k<7;k++) for(int i=0;i<8;i++) PLH[k][i]=PLH[k-1][H[i]-'1'];
  ifstream f(argv[1]); string l; set<Row> cs; while(getline(f,l)){ istringstream s(l); string a; int o; s>>a>>o; string h; while(s>>h) for(int k=0;k<7;k++){ Row x; for(int i=0;i<8;i++) x[PLH[k][i]]=h[i]-'1'; if(x[6]==6&&x[7]==7) cs.insert(x); } }
  C.assign(cs.begin(),cs.end()); if(C.size()!=23){ cout<<C.size()<<" courses\n"; return 1; } cout<<"courses"; for(auto&c:C){ cout<<' '; for(int x:c) cout<<x+1; } cout<<endl;
  array<int,7> w; vector<uint64_t> u(8,0); grow(0,w,u); cout<<ways.size()<<" ways for one method"<<endl; B all; all.set(); cover(all);
  cout<<covers<<" sharings; by most leads of one method in one course:"; for(int i=1;i<8;i++) cout<<' '<<i<<':'<<bySame[i]; cout<<"\n"<<kept<<" kept, "<<nsol<<" choices of lead head groups, "<<capped<<" sharings cut short\nspread: choices, fewest same-method leads together, fewest rounds blocks\n";
  for(auto&[s,t]:T){ for(size_t i=0;i<s.size();i++) cout<<(i?"+":"")<<s[i]; cout<<": "<<t[0]<<' '<<t[1]<<' '<<t[2]<<"\n"; } }
