#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <cmath>
#include <string>
#include <vector>
#include <map>
#include <set>
#include <array>
#include <algorithm>
#include <random>
#include <chrono>
#include <numeric>
using namespace std; typedef unsigned long long u64;
static const char*MN="BCESYLO"; static const char*HL[7]={"-58-14.58-58.36.14-14.58-14-18","-38-14-1258-36-14-58-16-78","-38-14-56-16-12-58-14-58","-36-14-58-36-14-58-36-78","-38-14-58-16-12-38-14-78","38-38.14-12-38.14-14.58.16-16.58","-56-14-56-38-14-58-14-58"};
static const char*LE[7]={"18","12","12","12","12","12","18"};
inline string app(string r,const string&p){int i=1;while(i<=8){if(p.find(char('0'+i))!=string::npos)i++;else{swap(r[i-1],r[i]);i+=2;}}return r;}
inline vector<string> pns(const char*s){vector<string>o;string c;for(const char*q=s;;q++){if(*q=='-'||*q=='.'||!*q){if(!c.empty())o.push_back(c);c="";if(*q=='-')o.push_back("");if(!*q)break;}else c+=*q;}return o;}
inline string tr(const string&x,const string&r){string o;for(char c:r)o+=x[c-'1'];return o;}
struct Lib{ vector<string> rows[7]; string end[7][3]; vector<string> lh; map<string,int> ix; vector<array<array<int,3>,7>> nxt; // next lead head by method and call: plain, bob, single; -1 if the tenors part
 string rl[3]={"12345678","13425678","14235678"}; // the part ends, as bells renamed
 vector<int> orb,rep; int turned(int h,int p){return ix[tr(rl[p],lh[h])];}
 Lib(){ for(int m=0;m<7;m++){auto h=pns(HL[m]);auto b=h;for(int i=(int)h.size()-2;i>=0;i--)b.push_back(h[i]);if(b.size()!=31){printf("bad %c %zu\n",MN[m],b.size());exit(1);}string r="12345678";rows[m].push_back(r);for(auto&p:b){r=app(r,p);rows[m].push_back(r);}end[m][0]=app(r,LE[m]);end[m][1]=app(r,"14");end[m][2]=app(r,"1234");}
  vector<string> pl={"12345678"};for(int i=0;i<6;i++)pl.push_back(tr(pl.back(),"13527486"));string s="23456";do{for(int j=0;j<7;j++){string h=tr("1"+s+"78",pl[j]);ix[h]=lh.size();lh.push_back(h);}}while(next_permutation(s.begin(),s.end()));
  nxt.resize(840);for(int h=0;h<840;h++)for(int m=0;m<7;m++)for(int c=0;c<3;c++){auto f=ix.find(tr(lh[h],end[m][c]));nxt[h][m][c]=f==ix.end()?-1:f->second;}
  orb.assign(840,-1);for(int h=0;h<840;h++)if(orb[h]<0){int o=rep.size();rep.push_back(h);for(int p=0;p<3;p++)orb[turned(h,p)]=o;} } };
// a lead rung in all three parts is numbered orbit*7+method
struct Three{ Lib L; int N; vector<vector<int>> cf; vector<char> self; vector<vector<int>> work; int NE=196; vector<int> tenor;
 Three(){N=L.rep.size()*7;cf.resize(N);self.assign(N,1);work.resize(N);tenor.resize(N);map<string,vector<int>> who; vector<vector<string>> cr(N);
  for(int x=0;x<N;x++){int h=L.rep[x/7],m=x%7;for(auto&r:L.rows[m]){string q=tr(L.lh[h],r),b=q;for(int p=1;p<3;p++)b=min(b,tr(L.rl[p],q));cr[x].push_back(b);}set<string> s(cr[x].begin(),cr[x].end());if(s.size()<32)self[x]=0;else for(auto&r:s)who[r].push_back(x);
   for(int i=1;i<8;i++){int b=L.lh[h][i]-'0';if(b>=5&&b<=7)work[x].push_back(m*28+(b-5)*7+i-1);if(b<=4)work[x].push_back(m*28+21+i-1);if(b==7)tenor[x]=i-1;}}
  vector<set<int>> s(N);for(auto&w:who)for(int a:w.second)for(int b:w.second)if(a!=b)s[a].insert(b);for(int x=0;x<N;x++)cf[x].assign(s[x].begin(),s[x].end()); }
};
