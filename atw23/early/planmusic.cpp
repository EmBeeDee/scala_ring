#include <cstdio>
#include <vector>
#include <array>
#include <map>
#include <string>
#include <fstream>
#include <sstream>
#include <algorithm>
#include <set>
using namespace std;
// Music each plan should give: the average music of a lead from each lead head over many methods of each lead head group
string ap(string r,const string&pl){ int i=1; if(pl=="-"){for(int k=0;k<8;k+=2)swap(r[k],r[k+1]);return r;} while(i<=8){ if(pl.find(char('0'+i))!=string::npos)i++; else {swap(r[i-1],r[i]);i+=2;} } return r; }
string comp(const string&a,const string&p){string o; for(char c:p)o+=a[c-'1']; return o;}
int main(int c,char**v){ const string R="12345678",ST="53246"; vector<string> LH={R}; for(int i=0;i<6;i++)LH.push_back(comp(LH.back(),"13527486")); set<string> run={"1234","2345","3456","4567","5678","8765","7654","6543","5432","4321"};
 vector<vector<vector<string>>> me(7); ifstream f("samplepns.txt"); string l; while(getline(f,l)){ vector<string> p; string t; for(char ch:l){ if(ch=='-'){if(t.size())p.push_back(t); t=""; p.push_back("-");} else if(ch=='.'){if(t.size())p.push_back(t); t="";} else t+=ch;} if(t.size())p.push_back(t); if(p.size()!=16)continue; vector<string> rows={R}; string x=R; for(int i=0;i<16;i++){x=ap(x,p[i]);rows.push_back(x);} for(int i=14;i>=0;i--){x=ap(x,p[i]);rows.push_back(x);} x=ap(x,"12"); for(int k=1;k<7;k++)if(LH[k]==x&&me[k].size()<250)me[k].push_back(rows); }
 vector<string> co; map<string,int> ix; string s="23456"; do{ix[s]=co.size();co.push_back(s);}while(next_permutation(s.begin(),s.end())); auto head=[&](const string&k){string h=R; for(int i=0;i<5;i++)h[ST[i]-'1']=k[i]; return h;};
 vector<double> E(120*7*7,0); for(int k=0;k<120;k++)for(int p=0;p<7;p++){string h=comp(head(co[k]),LH[p]); for(int o=1;o<7;o++){long m=0; for(auto&rw:me[o])for(auto&r:rw){string y=comp(h,r); m+=run.count(y.substr(0,4))+run.count(y.substr(4)); if(y.substr(4)=="6578")m++;} E[(k*7+p)*7+o]=me[o].size()?(double)m/me[o].size():0;}}
 for(int o=1;o<7;o++)fprintf(stderr,"%c:%d ",'a'+o-1,(int)me[o].size()); fprintf(stderr,"methods sampled\n");
 vector<string> inv; for(auto&q:co)inv.push_back(q); int ln=0; ifstream g(v[1]); while(getline(g,l)){ istringstream w(l.substr(l.find('|')+1)); string t; vector<array<int,3>> L; set<string> cs; while(w>>t&&t!="|"){ int o=t[0]-'a'+1; for(int p=0;p<7;p++){string k=t.substr(2+p*6,5); L.push_back({ix[k],p,o}); if(p==0||c>2)cs.insert(k);} }
   double best=0; string bk; for(auto&k0:cs){ map<char,char> m; for(int i=0;i<5;i++)m[k0[i]]=ST[i]; double z=0; for(auto&a:L){string k=co[a[0]],n; for(char ch:k)n+=m[ch]; z+=E[(ix[n]*7+a[1])*7+a[2]];} if(z>best){best=z;bk=k0;} } printf("%.1f %d %s\n",best,ln++,bk.c_str()); } }
