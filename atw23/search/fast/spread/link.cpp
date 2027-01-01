// link COURSES-FILE CHOICES OUT: which choices of lead head groups can be joined into one round block by bobs, trying every set of bobs; the first line of COURSES-FILE lists the courses
#include <algorithm>
#include <array>
#include <fstream>
#include <iostream>
#include <map>
#include <set>
#include <sstream>
#include <vector>
using namespace std; typedef array<int,8> Row;
int main(int argc,char**argv){ string H="13527486"; int PL[7][8]; for(int i=0;i<8;i++) PL[0][i]=i; for(int k=1;k<7;k++) for(int i=0;i<8;i++) PL[k][i]=PL[k-1][H[i]-'1'];
  ifstream f(argv[1]); string l; getline(f,l); istringstream s(l); string a; s>>a; map<Row,int> id; vector<Row> L; while(s>>a) for(int k=0;k<7;k++){ Row x; for(int i=0;i<8;i++) x[i]=a[PL[k][i]]-'1'; id[x]=L.size(); L.push_back(x); }
  // three lead heads which bobs exchange: places 2, 3 and 4 turned round
  vector<array<int,3>> Q; for(int i=0;i<161;i++){ Row x=L[i],y=x,z=x; y[1]=x[3]; y[2]=x[1]; y[3]=x[2]; z[1]=x[2]; z[2]=x[3]; z[3]=x[1]; if(id.count(y)&&id.count(z)&&i<id[y]&&i<id[z]) Q.push_back({i,id[y],id[z]}); }
  int q=Q.size(); cout<<L.size()<<" leads, "<<q<<" sets of three bobs, so at most "<<2*q+1<<" blocks can be joined"<<endl; if(q>24) return 1;
  ifstream c(argv[2]); ofstream out(argv[3]); map<string,array<long,3>> T; long n=0,done=0; vector<int> nx(161);
  while(getline(c,l)){ istringstream s(l); int big,num,self,cyc; string sz,m; s>>big>>num>>self>>cyc>>sz; auto&t=T[sz]; if(!t[0]) t[2]=999; t[0]++; n++; if(cyc>2*q+1||cyc%2==0) continue;
    while(s>>m){ int g=m[0]-'0'; m=m.substr(2); replace(m.begin(),m.end(),',',' '); istringstream z(m); int v; for(int k=0;k<7;k++){ z>>v; nx[v*7+k]=v*7+(k+g)%7; } }
    // blocks as short chains between leads which a bob could follow
    vector<int> pre(161); for(int i=0;i<161;i++) pre[nx[i]]=i; long ok=0,first=-1; int need=(cyc-1)/2; vector<int> end; map<int,int> at; for(auto&x:Q) for(int v:x){ at[v]=end.size(); end.push_back(v); }
    int E=end.size(); vector<int> to(E); bool lost=false; { vector<char> seen(161,0); for(int e=0;e<E;e++){ int x=end[e]; do{ seen[x]=1; x=nx[x]; }while(!at.count(x)); to[e]=at[x]; } for(char v:seen) lost|=!v; } if(lost) continue;
    // to[e]: from the lead headed end[e], the next lead head in a set of three; a bob set turns its three lead heads round
    for(long b=0;b<1L<<q;b++){ if(__builtin_popcountl(b)<need) continue; int x=0,k=0; do{ x=to[x]; if(b>>(x/3)&1) x=x/3*3+(x%3+1)%3; k++; }while(x&&k<=E); if(k==E&&!x){ ok++; if(first<0) first=b; } }
    if(ok){ done++; t[1]++; t[2]=min<long>(t[2],self); out<<ok<<' '<<first<<' '<<l<<'\n'; } }
  cout<<n<<" choices, "<<done<<" can be joined by bobs alone\nspread: choices, joined, fewest same-method leads together\n"; for(auto&[s,t]:T) if(t[1]) cout<<s<<": "<<t[0]<<' '<<t[1]<<' '<<t[2]<<"\n"; }
