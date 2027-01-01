#include <vector>
#include <map>
#include <fstream>
#include <iostream>
#include <cstdio>
#include <string>
#include <algorithm>
#include <array>
using namespace std; typedef unsigned long long U; struct Bl{U m;int sg;array<float,240> f;int parts;}; vector<U> B; string C[120]; double Mf[120],Mb[120]; int ix(const string&s){for(int i=0;i<120;i++)if(C[i]==s)return i;return -1;} int rel[120][120];
int parts(U s){int p[60];for(int i=0;i<60;i++)p[i]=i;auto f=[&](int x){while(p[x]!=x)x=p[x];return x;};int n=__builtin_popcountll(s);for(U q:B)if((q&s)==q){int a=__builtin_ctzll(q);U r=q&(q-1);while(r){int b=__builtin_ctzll(r);r&=r-1;int x=f(a),y=f(b);if(x!=y){p[y]=x;n--;}}}return n;}
struct Lk{int l,n;int c[5];U p,q;}; static vector<Lk> LK; static unsigned rs=1; static unsigned rnd(){rs^=rs<<13;rs^=rs>>17;rs^=rs<<5;return rs;}
// fewest singles found in a few random attempts at joining every course, or -1
static int joinS(U P,U Q,int tries){ static vector<const Lk*> b,z; b.clear();z.clear(); for(auto&k:LK) if((k.p&P)==k.p&&(k.q&Q)==k.q) (k.n>2?b:z).push_back(&k); int cnt=__builtin_popcountll(P)+__builtin_popcountll(Q); int p[120]; auto f=[&](int x){while(p[x]!=x)x=p[x];return x;};
 {for(int i=0;i<120;i++)p[i]=i;int n=cnt;for(auto*v:{&b,&z})for(auto*k:*v)for(int j=1;j<k->n;j++){int x=f(k->c[0]),y=f(k->c[j]);if(x!=y){p[y]=x;n--;}}if(n>1)return -1;}
 int best=-1; for(int t=0;t<tries;t++){for(int i=0;i<120;i++)p[i]=i;bool use[120][7]={{0}};int n=cnt,ns=0;for(auto*v:{&b,&z}){for(int i=v->size()-1;i>0;i--)swap((*v)[i],(*v)[rnd()%(i+1)]);for(auto*k:*v){int r[5];bool ok=true;for(int j=0;j<k->n;j++){r[j]=f(k->c[j]);if(use[k->c[j]][k->l])ok=false;for(int h=0;h<j;h++)if(r[h]==r[j])ok=false;}if(!ok)continue;for(int j=0;j<k->n;j++){use[k->c[j]][k->l]=true;if(j)p[r[j]]=r[0];}n-=k->n-1;ns+=k->n==2;}}if(n==1&&(best<0||ns<best))best=ns;}return best<0?-1:2*best;}
int main(int argc,char**argv){ {ifstream f("cmusic.txt");string s;double a,b;int i=0;while(f>>s>>a>>b){C[i]=s;Mf[i]=a;Mb[i++]=b;}} for(int x=0;x<120;x++)for(int c=0;c<120;c++){char m[128];for(int k=0;k<5;k++)m[(int)C[x][k]]="53246"[k];string t=C[c];for(char&q:t)q=m[(int)q];rel[c][x]=ix(t);}
 {ifstream f("../chk/bobsets.txt");int a,b,c;while(f>>a>>b>>c)B.push_back(1ULL<<a|1ULL<<b|1ULL<<c);} vector<U> Bp=B; int sw[60]; for(int i=0;i<60;i++){string t=C[i];for(char&q:t)q=q=='5'?'6':q=='6'?'5':q;sw[i]=ix(t)-60;}
 auto mapN=[&](U s){U r=0;while(s){int b=__builtin_ctzll(s);s&=s-1;r|=1ULL<<sw[b];}return r;}; vector<U> Bn;for(U b:Bp)Bn.push_back(mapN(b));
 {ifstream f(argc>2?argv[2]:"links.txt");Lk k;while(f>>k.l>>k.n){k.p=k.q=0;for(int j=0;j<k.n;j++){f>>k.c[j];if(k.c[j]<60)k.p|=1ULL<<k.c[j];else k.q|=1ULL<<(k.c[j]-60);}LK.push_back(k);}} map<int,vector<Bl>> S[2]; for(int n=6;n<12;n++){ifstream g("../chk/all"+to_string(n)+".txt");U x;while(g>>x)for(int sg=0;sg<2;sg++){Bl b;b.sg=sg;b.m=sg?mapN(x):x;for(int st=0;st<120;st++){double a=0,c=0;U t=b.m;while(t){int q=__builtin_ctzll(t)+60*sg;t&=t-1;a+=Mf[rel[q][st]];c+=Mb[rel[q][st]];}b.f[st]=a;b.f[120+st]=c;}S[sg][n].push_back(b);}}
 struct R{float v;int st,ps;int t[3];int id[3];int sg[3];}; int T[5][3]={{9,7,7},{10,7,6},{11,6,6},{9,8,6},{8,8,7}}; double lim=argc>1?atof(argv[1]):0; FILE*out=fopen(argc>3?argv[3]:"plans.txt","w");
 for(auto&t:T) for(int o=0;o<3;o++){ if(o&&t[o]==t[o-1])continue; int a=t[(o+1)%3],b=t[(o+2)%3],c=t[o]; if(a<b)swap(a,b); // a and b positive, c negative
  auto&A=S[0][a];auto&BB=S[0][b];auto&N=S[1][c]; vector<int> reps; {vector<bool> seen(A.size());map<U,int> at;for(int i=0;i<(int)A.size();i++)at[A[i].m]=i;for(int i=0;i<(int)A.size();i++)if(!seen[i]){reps.push_back(i);for(int by=0;by<60;by++){U r=0,s=A[i].m;while(s){int q=__builtin_ctzll(s);s&=s-1;r|=1ULL<<rel[q][by];}auto it=at.find(r);if(it!=at.end())seen[it->second]=true;}}}
  vector<int> pn; for(auto&n:N){B=Bn;pn.push_back(parts(n.m));} map<int,pair<float,long>> bestBy; vector<R> top; long tot=0; double sum=0;
  for(int i:reps)for(int j=0;j<(int)BB.size();j++){if(A[i].m&BB[j].m)continue;U pos=A[i].m|BB[j].m;B=Bp;int pp=parts(pos);array<float,240> f;for(int s=0;s<240;s++)f[s]=A[i].f[s]+BB[j].f[s];int stp[46],ns=0;U s=pos;while(s){int q=__builtin_ctzll(s);s&=s-1;stp[ns++]=q;stp[ns++]=q+120;}
   for(int k=0;k<(int)N.size();k++){float v=0;int bs=0;for(int x=0;x<ns;x++){float z=f[stp[x]]+N[k].f[stp[x]];if(z>v){v=z;bs=stp[x];}}U w=N[k].m;while(w){int q=__builtin_ctzll(w)+60;w&=w-1;for(int d:{q,q+120}){float z=f[d]+N[k].f[d];if(z>v){v=z;bs=d;}}}tot++;sum+=v;if(v>lim){int js=joinS(pos,N[k].m,6);if(js<0)continue;int ps=js/2+1;auto&e=bestBy[ps];e.second++;if(v>e.first)e.first=v;R r;r.v=v;r.st=bs;r.ps=ps;r.t[0]=a;r.t[1]=b;r.t[2]=c;r.id[0]=i;r.id[1]=j;r.id[2]=k;top.push_back(r);}}}
  sort(top.begin(),top.end(),[](const R&x,const R&y){return x.v>y.v;}); printf("%d+%d with %d of the other sign: %ld combinations, mean %.1f; joinable ones over the limit by singles:",a,b,c,tot,sum/max(1L,tot)); for(auto&e:bestBy)printf(" %d:%.1f(x%ld)",2*(e.first-1),e.second.first,e.second.second); puts(""); fflush(stdout);
  for(int q=0;q<(int)top.size()&&q<3000;q++){auto&r=top[q];fprintf(out,"%.2f %d %d%s %d+%d-%d",r.v,2*(r.ps-1),r.st%120,r.st>=120?"b":"f",a,b,c);for(int z=0;z<3;z++){U m=z==0?A[r.id[0]].m:z==1?BB[r.id[1]].m:N[r.id[2]].m;int f=1;while(m){int x=__builtin_ctzll(m)+(z==2?60:0);m&=m-1;fprintf(out,"%s%s",f?" ":",",C[x].c_str());f=0;}}fprintf(out,"\n");} }
}
