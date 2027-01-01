#include <cmath>
// csp DIR SECONDS WANT: chooses sharing-out, lead head group and opening for every method at once, so that all the openings are true together
#include <algorithm>
#include <array>
#include <bitset>
#include <chrono>
#include <cstdio>
#include <fstream>
#include <functional>
#include <map>
#include <random>
#include <set>
#include <sstream>
#include <string>
#include <vector>
using namespace std; typedef bitset<10080> BS; static string ap(const string&r,const string&p){string o(8,' ');for(int i=0;i<8;i++)o[i]=r[p[i]-'1'];return o;}
struct V{int g,o;BS b;vector<int> to;}; struct Pl{int b;vector<int> cell;vector<V> v;};
int main(int argc,char**argv){ string d=argv[1]; double secs=atof(argv[2]); int want=atoi(argv[3]); auto t0=chrono::steady_clock::now(); auto now=[&]{return chrono::duration<double>(chrono::steady_clock::now()-t0).count();}; mt19937 rn(argc>4?atoi(argv[4]):1);
 vector<array<string,3>> op; {ifstream f("openings.txt");array<string,3> o;while(f>>o[0]>>o[1]>>o[2])op.push_back(o);} string H="13527486",P12="12436587"; vector<string> PL{"12345678"};for(int i=0;i<6;i++)PL.push_back(ap(PL.back(),H)); map<string,int> id,cid; auto num=[&](const string&r){return id.emplace(r,(int)id.size()).first->second;};
 vector<Pl> P; int NB=0; {ifstream f(d+"/table.in");string l;while(getline(f,l)){stringstream s(l);int b,g;string h;s>>b>>g;NB=max(NB,b+1);vector<string> lh,hs;while(s>>h){lh.push_back(h);hs.push_back(h);hs.push_back(ap(ap(h,PL[g]),P12));} if(g==1){Pl p;p.b=b;for(int i=0;i<7;i++){string r=lh[i];while(!(r[6]=='7'&&r[7]=='8'))r=ap(r,H);p.cell.push_back(cid.emplace(r,(int)cid.size()).first->second*7+i);}P.push_back(p);} Pl&p=P.back(); vector<int> to;for(int c:p.cell)to.push_back(c/7*7+(c%7+g)%7); for(int o=0;o<(int)op.size();o++){V x;x.g=g;x.o=o;x.to=to;bool ok=true;for(auto&r0:hs){string r=r0;for(int i=0;i<4&&ok;i++){int n=num(r);if(x.b[n])ok=false;x.b[n]=1;if(i<3)r=ap(r,op[o][i]);}if(!ok)break;}if(ok)p.v.push_back(x);}}}
 vector<vector<vector<int>>> til(NB); for(int B=0;B<NB;B++){ set<int> cells;vector<int> ids;for(int i=0;i<(int)P.size();i++)if(P[i].b==B){ids.push_back(i);for(int c:P[i].cell)cells.insert(c);} set<int> used;vector<int> ch; function<void()> go=[&]{int bc=-1;for(int c:cells)if(!used.count(c)){bc=c;break;}if(bc<0){til[B].push_back(ch);return;}for(int i:ids){bool h=false,ok=true;for(int c:P[i].cell){h|=c==bc;ok&=!used.count(c);}if(!h||!ok)continue;for(int c:P[i].cell)used.insert(c);ch.push_back(i);go();ch.pop_back();for(int c:P[i].cell)used.erase(c);}}; go(); }
 long combos=1;printf("sharings-out:");for(auto&t:til){printf(" %zu",t.size());combos*=t.size();} puts(""); map<int,int> lows;long oks=0;int found=0,dead=0,open_=0,tried=0; vector<int> order(combos);for(int i=0;i<combos;i++)order[i]=i;shuffle(order.begin(),order.end(),rn); FILE*out=fopen((d+"/csp.txt").c_str(),"w");
 for(int z:order){ if(now()>secs||tried>=want)break; tried++; vector<int> e;int q=z;for(auto&t:til){for(int i:t[q%t.size()])e.push_back(i);q/=t.size();} int N=e.size(); set<int> all;for(int i:e)for(int c:P[i].cell)all.insert(c); vector<vector<int>> dom(N); for(int i=0;i<N;i++)for(int k=0;k<(int)P[e[i]].v.size();k++){bool ok=true;for(int c:P[e[i]].v[k].to)ok&=all.count(c)>0;if(ok)dom[i].push_back(k);}
  // anneal on the number of clashing pairs
  int MM=0;vector<int> off(N+1,0);for(int i=0;i<N;i++)off[i+1]=off[i]+dom[i].size();MM=off[N]; vector<const V*> val(MM);vector<int> own(MM);for(int i=0;i<N;i++)for(size_t k=0;k<dom[i].size();k++){val[off[i]+k]=&P[e[i]].v[dom[i][k]];own[off[i]+k]=i;} bool empty=false;for(int i=0;i<N;i++)empty|=dom[i].empty();if(empty){dead++;continue;}
  vector<uint8_t> X((size_t)MM*MM,0); for(int a=0;a<MM;a++)for(int b=a+1;b<MM;b++)if(own[a]!=own[b]){ int c=(val[a]->b&val[b]->b).any()?1:0; for(int x:val[a]->to)for(int y:val[b]->to)if(x==y)c=1; X[(size_t)a*MM+b]=X[(size_t)b*MM+a]=c; }
  vector<int> pen(MM,0),cur(N); auto add=[&](int a,int s){uint8_t*x=&X[(size_t)a*MM];for(int b=0;b<MM;b++)pen[b]+=s*x[b];}; for(int i=0;i<N;i++){cur[i]=off[i]+rn()%dom[i].size();add(cur[i],1);} int low=99,ok=0; double share=secs/max(1L,min<long>(combos,atoi(argv[3]))),until=now()+share; long it=0; auto energy=[&]{int s=0;for(int i=0;i<N;i++)s+=pen[cur[i]];return s/2;};
  while(now()<until){ for(int step=0;step<6000;step++){ double be=0.8+step*4.2/6000; int i=rn()%N; double w=0;static vector<double> cu;cu.clear();for(int a=off[i];a<off[i+1];a++){w+=exp(-be*pen[a]);cu.push_back(w);} double r=w*(rn()/4294967296.0);int k=lower_bound(cu.begin(),cu.end(),r)-cu.begin();int a=off[i]+min<int>(k,cu.size()-1);if(a!=cur[i]){add(cur[i],-1);cur[i]=a;add(a,1);} it++; if(step>3000&&step%50==0){int en=energy();low=min(low,en);if(!en){
     map<int,int> gr,at;bool good=true;for(int q=0;q<N;q++){if(++gr[val[cur[q]]->g]>6)good=false;for(int c:P[e[q]].cell)at[c]=val[cur[q]]->g;} map<int,int> size;for(auto&c:at)size[c.first/7]++; for(auto&c:size){int s=0;while(!at.count(c.first*7+s))s++;int q=s,n=0;do{q=(q+at[c.first*7+q])%7;n++;}while(q!=s);good&=n==c.second;} ok++; if(good){static set<string> seen;string o;for(int q=0;q<N;q++)o+=" "+to_string(e[q])+":"+to_string(val[cur[q]]->g);if(seen.insert(o).second){found++;fprintf(out,"0 0%s\n",o.c_str());fflush(out);}} break;}} } }
  open_+=low>0; lows[low]++; oks+=ok; }
 printf("fewest clashing pairs reached:"); for(auto&l:lows)printf(" %d(x%d ways)",l.first,l.second); printf("; true openings %ld times, %d distinct arrangements with every course coming round\n",oks,found);
 printf("%s: %ld ways to share out the leads, %d tried: %d arrangements, %d impossible, %d with no solution seen (%.0fs)\n",d.c_str(),combos,tried,found,dead,open_,now()); }
