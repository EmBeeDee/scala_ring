// Every way to put two or three separate blocks of one sign together to make 23 courses: how few parts can bobs leave?
#include <cstdio>
#include <fstream>
#include <map>
#include <sstream>
#include <string>
#include <vector>
#include <unordered_set>
using namespace std; typedef unsigned long long U; vector<U> bob,six; int perm[60][60];
static int parts(U s,bool big){ int left=0; vector<U> in; for(U q:bob)if((q&s)==q)in.push_back(q); if(big)for(U q:six)if((q&s)==q)in.push_back(q); while(s){ U r=s&-s; for(bool g=true;g;){g=false;for(U q:in)if((q&r)&&(q&~r)){r|=q;g=true;}} s&=~r; left++; } return left; }
int main(){ {ifstream f("links16.txt");string l;while(getline(f,l)){stringstream s(l);int p,n,c;s>>p>>n;U m=0;bool pos=true;for(int i=0;i<n;i++){s>>c;if(c>=60)pos=false;else m|=1ULL<<c;}if(pos&&n==3)bob.push_back(m);if(pos&&n==5)six.push_back(m);}}
 {ifstream f("perms.txt");for(auto&p:perm)for(int&x:p)f>>x;} map<int,vector<U>> S;for(int n=6;n<=12;n++){ifstream f("../chk/all"+to_string(n)+".txt");U x;while(f>>x)if(__builtin_popcountll(x)==n)S[n].push_back(x);}
 int T[6][3]={{12,11,0},{11,6,6},{10,7,6},{9,8,6},{9,7,7},{8,8,7}}; for(auto&t:T){ auto&A=S[t[0]]; vector<U> reps; unordered_set<U> seen; for(U a:A)if(!seen.count(a)){reps.push_back(a);for(auto&p:perm){U r=0,s=a;while(s){r|=1ULL<<p[__builtin_ctzll(s)];s&=s-1;}seen.insert(r);}}
  long n=0; map<int,long> h,hb; vector<U> none{0}; auto&C=t[2]?S[t[2]]:none; for(U a:reps)for(U b:S[t[1]])if(!(a&b)){U ab=a|b;for(U c:C)if(!(ab&c)){n++; int z=parts(ab|c,true); hb[z]++; h[parts(ab|c,false)]++; if(z==1) printf("LINKED %d %d %d %llu %llu %llu\n",t[0],t[1],t[2],a,b,c);}}
  printf("%d+%d%s: %zu block sets (%zu up to renumbering), %ld combinations, parts left by bobs:",t[0],t[1],t[2]?("+"+to_string(t[2])).c_str():"",A.size(),reps.size(),n); for(auto&e:h)printf(" %d(x%ld)",e.first,e.second); printf(" | with 6ths place bobs too, fewest %d\n",hb.empty()?-1:hb.begin()->first); fflush(stdout);} }
