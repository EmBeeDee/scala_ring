#include "base.h"
int main(int c,char**v){ int seed=atoi(v[1]); double secs=atof(v[2]); double wc=atof(v[3]); double T0=atof(v[4]),T1=atof(v[5]); long steps=atol(v[6]); int show=atoi(v[7]);
 Three t; mt19937_64 r(seed); vector<vector<int>> op(49); long d=0;int ok=0; for(int x=0;x<t.N;x++)if(t.self[x]){op[x%7*7+t.tenor[x]].push_back(x);d+=t.cf[x].size();ok++;}
 vector<vector<char>> M(t.N,vector<char>(t.N,0));for(int x=0;x<t.N;x++)for(int y:t.cf[x])M[x][y]=1;
 if(show){printf("leads %d of which true in themselves %d, false against %.1f others on average; choices by method:",t.N,ok,d/(double)ok);for(int m=0;m<7;m++){int k=0;for(int j=0;j<7;j++)k+=op[m*7+j].size();printf(" %c%d",MN[m],k);}puts("");}
 auto t0=chrono::steady_clock::now();auto el=[&]{return chrono::duration<double>(chrono::steady_clock::now()-t0).count();}; uniform_real_distribution<double> U(0,1);
 map<int,int> hist;int best=99;long runs=0; while(el()<secs){ vector<int> s(49),F(t.N,0),A(196,0);int con=0,lack=196; auto on=[&](int x){con+=F[x];for(int y:t.cf[x])F[y]++;for(int w:t.work[x])if(!A[w]++)lack--;}; auto off=[&](int x){for(int y:t.cf[x])F[y]--;con-=F[x];for(int w:t.work[x])if(!--A[w])lack++;};
  for(int i=0;i<49;i++){s[i]=op[i][r()%op[i].size()];on(s[i]);} int lo=99; for(long k=0;k<steps;k++){ double T=T0*pow(T1/T0,k/(double)steps); int i=r()%49,x=s[i],y=op[i][r()%op[i].size()]; if(x==y)continue; int dc=F[y]-M[x][y]-F[x]; int dl=0; for(int w:t.work[x])if(--A[w]==0)dl++; for(int w:t.work[y])if(A[w]++==0)dl--; 
    double de=wc*dc+dl; for(int w:t.work[y])A[w]--; for(int w:t.work[x])A[w]++; if(de<=0||U(r)<exp(-de/T)){off(x);on(y);s[i]=y;} if(con==0&&lack<lo){lo=lack; if(lack<best){best=lack;printf("%.0fs least work missing %d:",el(),lack);for(int z:s)printf(" %d",z);puts("");fflush(stdout);if(!best)return 0;}} }
  hist[lo]++;runs++; }
 printf("seed %d runs %ld: least missing with nothing false ->",seed,runs);for(auto&h:hist)printf(" %d:%d",h.first,h.second);puts(""); }
