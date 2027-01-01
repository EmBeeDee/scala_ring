// For each linked one-sign set of courses, tries every way to choose non-clashing sets of calls, looking for one round block.
#include <cstdio>
#include <fstream>
#include <iostream>
#include <sstream>
#include <string>
#include <vector>
#include <map>
#include <algorithm>
using namespace std; struct K{int l;vector<int> c;string w;}; vector<K> v; int best; long nodes; vector<int> S; string bestS;
static void go(size_t i,vector<int> par,vector<vector<char>>&use,int n,string ch){ nodes++; if(n<best){best=n;bestS=ch;} if(n==1||i==v.size()||nodes>60000000)return; int g=0; auto&k=v[i]; bool ok=true; vector<int> r; for(int c:k.c){if(use[c][k.l])ok=false;if(find(r.begin(),r.end(),par[c])!=r.end())ok=false;r.push_back(par[c]);}
 if(ok){auto q=par;for(int&x:q)if(find(r.begin(),r.end(),x)!=r.end())x=r[0];for(int c:k.c)use[c][k.l]=1;go(i+1,q,use,n-(int)k.c.size()+1,ch+" "+k.w+"@"+to_string(k.l));for(int c:k.c)use[c][k.l]=0;if(best==1)return;} go(i+1,par,use,n,ch); }
int main(){ vector<string> C;{ifstream f("cmusic.txt");string s,a,b;while(f>>s>>a>>b)C.push_back(s);} auto ix=[&](const string&s){return int(find(C.begin(),C.end(),s)-C.begin());}; vector<K> all;{ifstream f("links-bx.txt");string l;while(getline(f,l)){stringstream s(l);K k;int n,c;s>>k.l>>n;while(n--){s>>c;k.c.push_back(c);}s>>k.w;all.push_back(k);}}
 ifstream f("linkedbx.txt");string line; map<string,int> h; while(getline(f,line)){ for(char&c:line)if(c==',')c=' '; stringstream s(line);string w;S.clear();while(s>>w)S.push_back(ix(w)); v.clear();for(auto&k:all){bool in=true;for(int c:k.c)in&=find(S.begin(),S.end(),c)!=S.end();if(in)v.push_back(k);} vector<int> par(120);for(int i=0;i<120;i++)par[i]=i; vector<vector<char>> use(120,vector<char>(7,0)); best=99;nodes=0;go(0,par,use,S.size(),""); h["fewest separate parts "+to_string(best)+" from "+to_string(v.size())+" sets of calls"+(nodes>60000000?" (stopped early)":" (exhaustive)")+(best==1?bestS:"")]++; } for(auto&e:h)printf("%d plans: %s\n",e.second,e.first.c_str()); }
