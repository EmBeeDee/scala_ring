// open DIR KEEP MAXPER: keeps the arrangements in DIR/best.txt for which every method can have an opening (treble in 1-2) true against all the others
#include <algorithm>
#include <array>
#include <bitset>
#include <cstdio>
#include <fstream>
#include <functional>
#include <iostream>
#include <map>
#include <sstream>
#include <string>
#include <vector>
using namespace std; typedef bitset<10080> BS; static string ap(const string&r,const string&p){string o(8,' ');for(int i=0;i<8;i++)o[i]=r[p[i]-'1'];return o;}
int main(int argc,char**argv){ string d=argv[1]; int keep=atoi(argv[2]),per=atoi(argv[3]); vector<array<string,3>> op; {ifstream f("openings.txt");array<string,3> o;while(f>>o[0]>>o[1]>>o[2])op.push_back(o);} string H="13527486",P12="12436587",P18="13254768"; vector<string> PL{"12345678"};for(int i=0;i<6;i++)PL.push_back(ap(PL.back(),H)); map<string,int> id; auto num=[&](const string&r){auto it=id.emplace(r,(int)id.size()).first;return it->second;};
 vector<vector<pair<int,BS>>> E; {ifstream f(d+"/table.in");string l;while(getline(f,l)){stringstream s(l);int b,g;string h;s>>b>>g;vector<string> hs;while(s>>h){hs.push_back(h);hs.push_back(ap(ap(h,PL[(g-1)%6+1]),g>6?P18:P12));}vector<pair<int,BS>> v;for(int o=0;o<(int)op.size();o++){if(g>6&&op[o][0][7]=='8')continue;BS x;bool ok=true;for(auto&r0:hs){string r=r0;for(int i=0;i<4&&ok;i++){int n=num(r);if(x[n])ok=false;x[n]=1;if(i<3)r=ap(r,op[o][i]);}if(!ok)break;}if(ok)v.push_back({o,x});}E.push_back(v);}}
 double a=0;for(auto&v:E)a+=v.size(); printf("%zu positions, %.1f openings each, %zu rows\n",E.size(),a/E.size(),id.size());
 ifstream f(d+"/best.txt"); ofstream out(d+"/open.txt"); string l; map<int,array<int,3>> n; int kept=0; while(getline(f,l)&&kept<keep){ stringstream s(l);double v;int st;string x;s>>v>>st;if(n[st][2]>=per)continue;vector<int> e;while(s>>x){int c=x.find(':');e.push_back(stoi(x.substr(0,c))*12+stoi(x.substr(c+1))-1);} int N=e.size(); vector<vector<int>> dom(N);for(int i=0;i<N;i++)for(int k=0;k<(int)E[e[i]].size();k++)dom[i].push_back(k); auto B=[&](int i,int k)->const BS&{return E[e[i]][k].second;};
  auto prune=[&](vector<vector<int>>&D){for(bool g=true;g;){g=false;for(int i=0;i<N;i++){auto&q=D[i];size_t z=q.size();q.erase(remove_if(q.begin(),q.end(),[&](int k){for(int j=0;j<N;j++)if(j!=i){bool any=false;for(int m:D[j])if((B(i,k)&B(j,m)).none()){any=true;break;}if(!any)return true;}return false;}),q.end());if(q.empty())return false;g|=q.size()<z;}}return true;}; n[st][0]++; if(!prune(dom))continue; n[st][1]++; double sz=0;for(auto&q:dom)sz+=q.size(); long nodes=0; function<bool(vector<vector<int>>)> solve=[&](vector<vector<int>> D)->bool{ if(++nodes>300)return false; int b=-1;for(int i=0;i<N;i++)if(D[i].size()>1&&(b<0||D[i].size()<D[b].size()))b=i; if(b<0)return true; for(int k:D[b]){auto E2=D;E2[b]={k};if(prune(E2)&&solve(E2))return true;}return false;}; if(!solve(dom))continue; n[st][2]++;kept++; out<<l<<"\n"; if(kept<=3)printf("  kept %.1f start %d, openings left per method %.1f\n",v,st,sz/N); }
 printf("start: tried/consistent/solvable "); for(auto&q:n)printf(" %d%s:%d/%d/%d",q.first%23,q.first>22?"b":"",q.second[0],q.second[1],q.second[2]); printf("\nkept %d\n",kept); }
