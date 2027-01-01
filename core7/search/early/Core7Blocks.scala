import net.snowtiger.ringing.{NamedMethod, PN, Row}
import java.util.SplittableRandom
import java.util.concurrent._

/** Lead heads with 7 and 8 coursing, as (perm of 2-6) * 7 + (place in the plain course), and the leads and transitions of the Core 7 */
object Cfg { val blocks=sys.props.getOrElse("blocks","EL") }
object T {
	val B=NamedMethod("Bristol",8,"-58-14.58-58.36.14-14.58-14-18","18"); val O=NamedMethod("O Cornwall",8,"-56-14-56-38-14-58-14-58","18"); val E=NamedMethod("E Lessness",8,"-38-14-56-16-12-58-14-58","12")
	val S=NamedMethod("Superlative",8,"-36-14-58-36-14-58-36-78","12"); val Y=NamedMethod("Yorkshire",8,"-38-14-58-16-12-38-14-78","12"); val L=NamedMethod("London",8,"38-38.14-12-38.14-14.58.16-16.58","12"); val C=NamedMethod("Cambridge",8,"-38-14-1258-36-14-58-16-78","12")
	val five=Array(B,C,O,S,Y,E,L); val NM=7; val seconds=five.map(m=>m.leadheadPN.isPlace(2)); val needM=five.map(m=>if(Cfg.blocks.contains(m.abbrev)) 0 else 1); val names=five.map(_.abbrev).mkString; val calls=Array("","-","'")
	val perms:Array[Array[Int]]=(2 to 6).permutations.map(p=>(1+:p:+7:+8).toArray).toArray; val permIx=perms.zipWithIndex.map{case(p,i)=>p.toList->i}.toMap
	val pb:Array[Array[Int]]={ val g=Row(Y.firstLeadHead.toString).toString.map(_-'0').toArray; Iterator.iterate((1 to 8).toArray)(x=>g.map(k=>x(k-1))).take(7).toArray }
	def mul(a:Array[Int],b:Array[Int])=b.map(k=>a(k-1))
	val N=840; val lh:Array[Array[Int]]=Array.tabulate(N)(h=>mul(perms(h/7),pb(h%7))); val lhIx=lh.zipWithIndex.map{case(r,i)=>r.toList->i}.toMap
	val inv=perms.map(p=>{val q=new Array[Int](8); for(i<-0 until 8) q(p(i)-1)=i+1; permIx(q.toList)}); val mulP=Array.tabulate(120,120)((a,b)=>permIx(mul(perms(a),perms(b)).toList))
	/** left multiplication by the part end 2->3->4 */
	val pe=permIx(List(1,3,4,2,5,6,7,8)); val orb=Array.fill(N)(-1); val ph=new Array[Int](N); val lhOf=Array.ofDim[Int](280,3)
	locally { var n=0; for(h<-0 until N if orb(h)<0){ var x=h; for(j<-0 until 3){ orb(x)=n; ph(x)=j; lhOf(n)(j)=x; x=mulP(pe)(x/7)*7+x%7 }; n+=1 }; require(n==280) }
	def rowsOf(h:Int,m:NamedMethod):Array[Array[Int]]=m.generateLead(Row(lh(h).mkString)).toArray.map(_.toString.map(_-'0').toArray)
	val leadRows:Map[String,Array[Array[Int]]]=five.map(m=>m.abbrev->rowsOf(0,m)).toMap
	for(m<-five) require(leadRows(m.abbrev).length==32)
	def key(r:Array[Int])={ var k=0; for(x<-r) k=k*8+(x-1); k }
	def rows(h:Int,ab:String):Array[Int]=leadRows(ab).map(r=>key(mul(lh(h),r)))
	def pn(p:String)=PN(p)
	def step(h:Int,m:NamedMethod,c:Int):Int={ val e=Row(mul(lh(h),leadRows(m.abbrev).last).mkString); val p=if(c==0) m.leadheadPN else if(c==1) PN("14") else PN("1234"); lhIx.getOrElse(e.apply(p).toString.map(_-'0').toList,-1) }
	/** next lead head of h by method m and call c, or -1 where the tenors would be parted */
	val next:Array[Array[Int]]=Array.tabulate(N)(h=>Array.tabulate(NM*3)(q=>step(h,five(q/3),q%3)))
	val plain2=Array.tabulate(N)(h=>step(h,Y,0))
	def swap34(h:Int)={ val r=lh(h).clone; val t=r(2); r(2)=r(3); r(3)=t; lhIx.getOrElse(r.toList,-1) }
	/** Leads of the five methods over the three part orbits: number = orbit*7+method */
	val NL=280*NM; val leadKeys:Array[Set[Int]]=Array.tabulate(NL)(l=>(0 until 3).flatMap(j=>rows(lhOf(l/NM)(j),five(l%NM).abbrev)).toSet)
	val selfFalse=leadKeys.map(_.size<96)
	val conf:Array[Byte]={ val by=scala.collection.mutable.HashMap[Int,List[Int]](); for(l<-0 until NL; k<-leadKeys(l)) by(k)=l::by.getOrElse(k,Nil); val a=new Array[Byte](NL*NL); for(v<-by.values; x<-v; y<-v) a(x*NL+y)=1; a }
	val nbr:Array[Array[Int]]=Array.tabulate(NL)(l=>(0 until NL).filter(k=>conf(l*NL+k)==1).toArray)
	/** All the work items: for each method, bells 5-8 in each place, then any of 2-4 in each place */
	val NA=NM*35; val atw:Array[Array[Int]]=Array.tabulate(NL)(l=>{ val r=lh(lhOf(l/NM)(0)); (1 until 8).map(p=>{ val b=r(p); (l%NM)*35+(if(b>=5) (b-5)*7 else 28)+p-1 }).toArray })
}

/** Blocks of three courses, one in each part at the same place, whose methods vary between them so that every bell rings all the work of each. A group is the methods of one block. */
object X { import T._
	val WD=(NL+63)/64; val hs:Array[Array[Int]]=Array.tabulate(120)(c=>Iterator.iterate(c*7)(plain2(_)).take(7).toArray)
	val groups:Array[Array[Int]]=Cfg.blocks.split(",").filter(_.nonEmpty).map(_.map(c=>names.indexOf(c)).toArray)
	/** sets of three courses, numbered 0-39: course sets(s)(j) is in part j */
	val setOf=Array.fill(120)(-1); val sets:Array[Array[Int]]={ val b=scala.collection.mutable.ArrayBuffer[Array[Int]](); for(c<-0 until 120 if setOf(c)<0){ val t=Array(c,mulP(pe)(c),mulP(pe)(mulP(pe)(c))); t.foreach(x=>setOf(x)=b.size); b+=t }; b.toArray }; require(sets.length==40)
	val heads:Array[Array[Int]]=sets.map(t=>(0 until 21).map(i=>hs(t(i%3))(i/3)).toArray)
	val NX=groups.length*40; val twoKeys:Array[Array[Set[Int]]]=Array.tabulate(NX)(x=>{ val g=groups(x/40); Array.tabulate(21*g.length)(i=>rows(heads(x%40)(i/g.length),five(g(i%g.length)).abbrev).toSet) })
	/** every arrangement of block x which is true and has all the work, as the chosen lead (place*methods+method) of each of its 21 */
	val arrs:Array[Array[Array[Byte]]]=Array.tabulate(NX)(x=>{ val g=groups(x/40); val TW=g.length; val Q=21*TW; val hd=heads(x%40); val rs=twoKeys(x); val cl=Array.tabulate(Q)(a=>(0 until Q).filter(y=>y/TW!=a/TW&&rs(a).exists(rs(y))).map(1L<<_).foldLeft(0L)(_|_)); val it=Array.tabulate(Q)(a=>(1 until 8).map(p=>1L<<((lh(hd(a/TW))(p)-2)*7+p-1)).foldLeft(0L)(_|_))
		val trip=(for(a<-0 until TW;b<-0 until TW;c<-0 until TW if Set(a,b,c).size==TW) yield Array(a,b,c)).toArray; val m=new Array[Byte](21); val out=scala.collection.mutable.ArrayBuffer[Array[Byte]]()
		def go(i:Int,used:Long,e:Array[Long]):Unit={ val got=e.map(x=>java.lang.Long.bitCount(x)).sum; if(i==7){ if(got==49*TW) out+=m.clone } else if(got+21*(7-i)>=49*TW){ var t=0; while(t<trip.length){ val v=trip(t); var u=used; val ne=e.clone; var ok=true; var j=0; while(ok&&j<3){ val a=(i*3+j)*TW+v(j); if((cl(a)&u)!=0) ok=false else { u|=1L<<a; m(i*3+j)=v(j).toByte; ne(v(j))|=it(a) }; j+=1 }; if(ok) go(i+1,u,ne); t+=1 } } }
		go(0,0L,new Array[Long](TW)); out.toArray })
	val ban:Array[Array[Long]]={ val by=new Array[List[Int]](1<<24); for(l<-0 until NL;k<-leadKeys(l)) by(k)=l::(if(by(k)==null) Nil else by(k)); twoKeys.map{ ks=>val w=new Array[Long](WD); for(s<-ks;k<-s if by(k)!=null;l<-by(k)) w(l>>6)|=1L<<(l&63); w } }
	/** arrangements of blocks x and y true to each other */
	def pairs(x:Int,y:Int,most:Int):List[(Array[Byte],Array[Byte])]={ val tx=groups(x/40).length; val ty=groups(y/40).length; val bad=twoKeys(y).map(k=>twoKeys(x).indices.filter(i=>twoKeys(x)(i).exists(k)).map(1L<<_).foldLeft(0L)(_|_)); val mx=arrs(x).map(a=>(0 until 21).map(i=>1L<<(i*tx+a(i))).foldLeft(0L)(_|_)); val out=scala.collection.mutable.ListBuffer[(Array[Byte],Array[Byte])]()
		for(b<-arrs(y) if out.size<most){ val f=(0 until 21).map(i=>bad(i*ty+b(i))).foldLeft(0L)(_|_); var i=0; while(i<mx.length&&out.size<most){ if((mx(i)&f)==0) out+=((arrs(x)(i),b)); i+=1 } }; out.toList }
	val clash:Array[Array[Int]]={ val a=Array.ofDim[Int](NX,NX); for(x<-0 until NX;y<-0 until x if x/40!=y/40){ val c=if(x%40==y%40) 9 else if(arrs(x).isEmpty||arrs(y).isEmpty) 9 else if(pairs(x,y,1).nonEmpty) 0 else 1; a(x)(y)=c; a(y)(x)=c }; a }
	val usable=arrs.map(_.nonEmpty)
	/** orbits of lead heads from which each set of courses can be singled in */
	val link:Array[Array[Boolean]]=Array.tabulate(40)(c=>{ val a=new Array[Boolean](280); for(h<-0 until N){ val w=swap34(h); if(w>=0&&setOf(w/7)==c) a(orb(h))=true }; a })
	def has(x:Int,l:Int)=((ban(x)(l>>6)>>>(l&63))&1).toInt
}

/** One part of the five methods as a round of leads: orbit, method*3+call, and change of part at each */
class Comp(val n:Int,val o:Array[Int],val q:Array[Int],val d:Array[Int],val xs:Array[Int])
object Core7Blocks { import T._
	val K=10; val wCall=Array(1.0,0.35,0.15)
	/** weight of all the ways from place a in the plain course to relative lead head r in k leads */
	val W:Array[Array[Array[Double]]]={ val w=Array.fill(K+1,7,N)(0.0); for(a<-0 until 7) w(0)(a)(a)=1; 
		for(k<-1 to K;a<-0 until 7;q<-0 until NM*3){ val x=next(a)(q); if(x>=0){ val b=inv(x/7); for(r<-0 until N){ val v=w(k-1)(x%7)(mulP(b)(r/7)*7+r%7); if(v>0) w(k)(a)(r)+=wCall(q%3)*v } } }; w }
	def ways(k:Int,x:Int,y:Int)=W(k)(x%7)(mulP(inv(x/7))(y/7)*7+y%7)

	class Run(slots:Array[Int],seed:Long,lo:Int,hi:Int,wF:Double,wA:Double,wK:Double,wB:Double,wX:Double){ val rnd=new SplittableRandom(seed)
		val M=64; var n=0; var o=new Array[Int](M); var q=new Array[Int](M); var d=new Array[Int](M); var xs=slots.map(m=>m*40+(0 until 40).find(c=>X.usable(m*40+c)).get); val G=new Array[Int](NL); val E2=slots.length; val inc=new Array[Int](280)
		val F=new Array[Int](NL); val A=new Array[Int](NA); var pairs=0; var miss=0; var bans=0; var links=0; var ncall=0
		def lead(i:Int)=o(i)*NM+q(i)/3
		def add(l:Int,s:Int)={ val v=nbr(l); var i=0; while(i<v.length){ F(v(i))+=s; i+=1 } }
		/** is lead i one after which the block may be singled in */
		def lk(qq:Int)=qq%3==0&&seconds(qq/3)
		/** courses with no lead to be singled in from */
		def unlinked={ var u=0; var e=0; while(e<E2){ val a=X.link(xs(e)%40); var i=0; var ok=false; while(!ok&&i<n){ if(lk(q(i))&&a(o(if(i+1==n) 0 else i+1))) ok=true; i+=1 }; if(!ok) u+=1; e+=1 }; u }
		def recount()={ java.util.Arrays.fill(F,0); java.util.Arrays.fill(A,0); java.util.Arrays.fill(G,0); pairs=0; ncall=0; for(l<-0 until NL;x<-xs) G(l)+=X.has(x,l); for(i<-0 until n){ pairs+=F(lead(i)); add(lead(i),1); atw(lead(i)).foreach(a=>A(a)+=1); if(q(i)%3>0) ncall+=1 }; bans=(0 until n).map(i=>G(lead(i))).sum
			miss=(0 until NA).count(a=>A(a)==0&&needM(a/35)==1); links=unlinked; xx=(for(a<-0 until E2;b<-0 until a) yield X.clash(xs(a))(xs(b))).sum }
		var xx=0
		def lenPen(k:Int)=if(k<lo) (lo-k)*1.5 else if(k>hi) (k-hi)*1.5 else 0.0
		def energy=wF*(pairs+wB*bans+wX*xx)+wA*miss+lenPen(n)+wL*links+wK*ncall; val wL=2.0; 
		def random(len:Int)={ n=len; var ok=false; while(!ok){ var x=rnd.nextInt(N); val s=x; val y=lhOf(orb(s))((ph(s)+1+rnd.nextInt(2))%3); var i=0; ok=true
			while(i<n&&ok){ val left=n-i; if(left<=K){ if(ways(left,x,y)<=0) ok=false else { val z=pick(left,x,y); o(i)=orb(x); q(i)=z; val w=next(x)(z); d(i)=(ph(w)-ph(x)+3)%3; x=w; i+=1 } }
				else { var z=rnd.nextInt(NM)*3+(if(rnd.nextInt(3)==0) 1 else 0); if(next(x)(z)<0) z=z/3*3; o(i)=orb(x); q(i)=z; val w=next(x)(z); d(i)=(ph(w)-ph(x)+3)%3; x=w; i+=1 } } }; recount() }
		def pick(left:Int,x:Int,y:Int)={ var u=rnd.nextDouble()*ways(left,x,y); var z=0; var r= -1; while(r<0&&z<NM*3){ val w=next(x)(z); if(w>=0){ val v=wCall(z%3)*ways(left-1,w,y); if(v>0){ u-=v; if(u<=0) r=z else lastOk=z } }; z+=1 }; if(r<0) lastOk else r }
		var lastOk=0
		val no=new Array[Int](K+1); val nq=new Array[Int](K+1); val nd=new Array[Int](K+1); val rl=new Array[Int](K+1); val nl=new Array[Int](K+1); val touched=new Array[Int](2*7*(K+1)); val mark=new Array[Int](NA)
		def snap=new Comp(n,o.clone,q.clone,d.clone,xs.clone)
		def load(c:Comp)={ n=c.n; o=c.o.clone; q=c.q.clone; d=c.d.clone; xs=c.xs.clone; recount() }
		val wt=new Array[Double](NM*3); val gd=new Array[Double](NM*3); val eF=new Array[Double](200); val eB=new Array[Double](40); val eA=new Array[Double](8); val eC=new Array[Double](3); var totE=0.0; var meanE=0.0; var near= -1; val met=scala.collection.mutable.HashSet[Long](); val tally=new Array[Int](40); var found=List[String]()
		/** tries to finish a state whose exact part is true and has all its work */
		def harvest()={ var k=xs.foldLeft(17L)(_*1000003+_); var i=0; while(i<n){ val z=(o(i)*21L+q(i)+1)*0x9E3779B97F4A7C15L; k+=(z^(z>>>29))*0xBF58476D1CE4E5B9L; i+=1 }
			if(met.add(k)){ val tx=quick(snap,rnd); if(tx.startsWith("no")) tally(39)+=1 else { val f=new Deviate.Run(tx,rnd.nextInt(1<<30),0.03); f.anneal(25000,0.6,0.12); var r=f.pairs+f.miss; if(r>0&&r<=2){ f.anneal(200000,0.4,0.1); r=f.pairs+f.miss }; tally(math.min(r,38))+=1
				if(r==0) { found::=f.text; Core7Blocks.synchronized{ println(s"TRUE ATW length ${f.length} deviation ${f.dev.len} for ${f.dev.ph.length}\n  ${f.text}"); System.out.flush() } } } } }
		def ready=pairs==0&&miss==0&&links==0&&bans+xx<=near; var best:Comp=null; var bestE=1e9; var acc=0L
		def anneal(moves:Long,t0:Double,t1:Double)={ var e=energy; best=snap; bestE=e; var mv=0L; var t=t0
			while(mv<moves&&bestE> -1e8){ if((mv&1023)==0){ t=t0*math.pow(t1/t0,mv.toDouble/moves); for(x<-0 until 200) eF(x)=math.exp(-wF*x/t); for(x<-0 until 40) eB(x)=math.exp(-wF*wB*x/t); for(x<-0 until 8) eA(x)=math.exp(wA*x/t); eC(0)=1; eC(1)=math.exp(-wK/t)*0.5; eC(2)=math.exp(-wK/t)*0.3 }; mv+=1
				if(E2>0&&rnd.nextInt(60)==0){ val c=rnd.nextInt(E2); val m=slots(c); val ls=Array.tabulate(n)(lead); val on=new Array[Int](n); var no2=0; var a=0; while(a<n){ if(lk(q(a))){ on(no2)=o((a+1)%n); no2+=1 }; a+=1 }
						var low=1e9; val en=new Array[Double](40); val cb=new Array[Int](40); val cx=new Array[Int](40); val cu=new Array[Int](40); var g=0; while(g<40){ val x=m*40+g; var v=0; a=0; while(a<n){ v+=X.has(x,ls(a)); a+=1 }; var w=0; a=0; while(a<E2){ if(a!=c) w+=X.clash(x)(xs(a)); a+=1 }; var u=1; val la=X.link(g); a=0; while(u==1&&a<no2){ if(la(on(a))) u=0; a+=1 }
							cb(g)=v; cx(g)=w; cu(g)=u; en(g)=if(X.usable(x)) wF*(wB*v+wX*w)+wL*u else 1e6; if(en(g)<low) low=en(g); g+=1 }
						var sum=0.0; g=0; while(g<40){ sum+=math.exp((low-en(g))/t); g+=1 }; var z=rnd.nextDouble()*sum; g= -1; while(z>=0&&g<39){ g+=1; z-=math.exp((low-en(g))/t) }
						val old=xs(c); val nw=m*40+g; if(nw!=old){ val og=old%40; e+=en(g)-en(og); bans+=cb(g)-cb(og); xx+=cx(g)-cx(og); links+=cu(g)-cu(og); xs(c)=nw; a=0; while(a<NL){ G(a)+=X.has(nw,a)-X.has(old,a); a+=1 }; if(e<bestE-1e-9){ best=snap; bestE=e }; if(ready) harvest() } }
				else { val i=rnd.nextInt(n); val k=1+rnd.nextInt(K); val r=rnd.nextInt(8); val k2=if(r==0) k-1 else if(r==1) k+1 else if(r==2) k-2 else if(r==3) k+2 else k
					if(k2>=1&&k2<=K&&n-k+k2<=M-2){ var sh=0; var j=0; while(j<k){ sh+=d((i+j)%n); j+=1 }
						var tot=0; j=0; while(j<n){ tot+=d(j); j+=1 }; val turn=if(rnd.nextInt(4)==0) 1+rnd.nextInt(2) else 0
						val x0=lhOf(o(i))(0); val end=o((i+k)%n); val y=lhOf(end)((sh+turn)%3); val y0=lhOf(end)(sh%3)
						if((tot+turn)%3!=0&&ways(k2,x0,y)>0) { var np=pairs; var nb=bans; var nc=ncall; var ms=miss
							def off(l:Int)={ add(l,-1); np-=F(l); nb-=G(l); val v=atw(l); var g=0; while(g<7){ A(v(g))-=1; if(A(v(g))==0) ms+=needM(v(g)/35); g+=1 } }
							def on(l:Int)={ np+=F(l); add(l,1); nb+=G(l); val v=atw(l); var g=0; while(g<7){ if(A(v(g))==0) ms-=needM(v(g)/35); A(v(g))+=1; g+=1 } }
							/** fills in the weight of every choice at x with left leads to go, returning the total */
							def weigh(x:Int,left:Int,yy:Int)={ var sum=0.0; var m=0; val ob=orb(x)*NM; val nx=next(x); while(m<NM){ val l=ob+m; val v=atw(l); var c=0; if(needM(m)==1){ var g=0; while(g<7){ if(A(v(g))==0) c+=1; g+=1 } }
								val tm=eF(F(l))*eB(G(l))*eA(c); var c1=0; while(c1<3){ val q1=m*3+c1; val w=nx(q1); val g1=if(w<0) 0.0 else ways(left-1,w,yy); val u=if(g1>0) tm*eC(c1)*g1 else 0.0; wt(q1)=u; gd(q1)=g1; sum+=u; c1+=1 }; m+=1 }; sum }
							j=0; while(j<k){ val a=(i+j)%n; rl(j)=lead(a); if(q(a)%3>0) nc-=1; off(rl(j)); j+=1 }
							var lr=0.0; var x=x0; j=0; while(j<k){ val z=q((i+j)%n); lr-=math.log(weigh(x,k-j,y0)/gd(z)); on(rl(j)); x=next(x)(z); j+=1 }
							j=0; while(j<k){ off(rl(j)); j+=1 }
							x=x0; j=0; while(j<k2){ val sum=weigh(x,k2-j,y); var u=rnd.nextDouble()*sum; var z= -1; var h=0; while(h<NM*3&&u>=0){ if(wt(h)>0){ z=h; u-=wt(h) }; h+=1 }
								lr+=math.log(sum/gd(z)); no(j)=orb(x); nq(j)=z; val w=next(x)(z); nd(j)=(ph(w)-ph(x)+3)%3; nl(j)=no(j)*NM+z/3; on(nl(j)); if(z%3>0) nc+=1; x=w; j+=1 }
							val nn=n-k+k2; var nk=0; if(E2>0){ var h=0; while(h<E2){ val la=X.link(xs(h)%40); var ok=false; j=0; while(!ok&&j<k2){ if(lk(nq(j))&&la(if(j+1<k2) no(j+1) else end)) ok=true; j+=1 }; j=k; while(!ok&&j<n){ val a=(i+j)%n; if(lk(q(a))&&la(if(j+1==n) (if(k2>0) no(0) else end) else o((a+1)%n))) ok=true; j+=1 }; if(!ok) nk+=1; h+=1 } }
							val ne=wF*(np+wB*nb+wX*xx)+wA*ms+lenPen(nn)+wL*nk+wK*nc
							val extra=lenPen(n)-lenPen(nn)+wL*(links-nk)
							if(math.log(rnd.nextDouble())<lr+extra/t){ if(math.abs(ne-e)>1e-9) acc+=1
								val oo=new Array[Int](M); val qq=new Array[Int](M); val dd=new Array[Int](M); j=0; while(j<k2){ oo(j)=no(j); qq(j)=nq(j); dd(j)=nd(j); j+=1 }
								j=k; while(j<n){ val a=(i+j)%n; oo(j-k+k2)=o(a); qq(j-k+k2)=q(a); dd(j-k+k2)=d(a); j+=1 }
								o=oo; q=qq; d=dd; n=nn; pairs=np; bans=nb; links=nk; ncall=nc; miss=ms; e=ne; if(e<bestE-1e-9){ best=snap; bestE=e }; if(ready) harvest() }
							else { j=0; while(j<k2){ off(nl(j)); j+=1 }; j=0; while(j<k){ on(rl(j)); j+=1 } } } } }
				totE+=e }
			meanE=totE/mv; load(best); this }
	}
	/** The whole peal, from a lead head with 7 and 8 at home, which may be called rounds by renaming the working bells */
	def text(c:Comp):String=full(c,if(c.xs.length==1) c.xs.map(x=>X.arrs(x)(0)) else { val v=X.pairs(c.xs(0),c.xs(1),1); if(v.isEmpty) c.xs.map(x=>X.arrs(x)(0)) else Array(v(0)._1,v(0)._2) })
	def quick(c:Comp,rnd:SplittableRandom):String=full(c,c.xs.map(x=>X.arrs(x)(rnd.nextInt(X.arrs(x).length))))
	def full(c:Comp,ar:Array[Array[Byte]]):String={ val s=(0 until c.n).find(i=>{val r=lh(lhOf(c.o(i))(0)); r(6)==7&&r(7)==8}).getOrElse(return "no home lead"); val sb=new StringBuilder; var p=0
		for(part<-0 until 3){ val left=scala.collection.mutable.Set(c.xs.indices:_*); for(j<-0 until c.n){ val i=(s+j)%c.n; val h=lhOf(c.o(i))(p); val z=c.q(i); sb.append(five(z/3).abbrev); val nx=next(h)(z); require(orb(nx)==c.o((i+1)%c.n)); p=ph(nx)
			val sw=if(z%3==0&&seconds(z/3)) swap34(nx) else -1; left.find(e=>sw>=0&&X.setOf(sw/7)==c.xs(e)%40) match { case Some(e)=>val g=X.groups(c.xs(e)/40); val hd=X.heads(c.xs(e)%40); sb.append("'["); var y=sw; for(_<-0 until 7){ val mm=g(ar(e)(hd.indexOf(y))); sb.append(five(mm).abbrev); y=next(y)(mm*3) }; sb.append("]' "); left-=e; case None=>sb.append(calls(z%3)); if(z%3>0) sb.append(" ") } }; sb.append("| "); if(left.nonEmpty) return "not all linked" }
		sb.toString }
	def main(a:Array[String]):Unit={ val z=System.nanoTime; val g=a.map(_.split("=")).filter(_.length==2).map(x=>x(0)->x(1)).toMap; def d(k:String,v:Double)=g.get(k).map(_.toDouble).getOrElse(v)
		val moves=d("moves",1e7).toLong; val jobs=d("jobs",2).toInt; val t0=d("t0",1); val t1=d("t1",0.3); val lo=d("lo",46).toInt; val hi=d("hi",48).toInt; val wF=d("wF",1); val wA=d("wA",1); val wK=d("wK",0.02); val base=d("seed",1).toLong; val show=d("show",2)
		def secs=(System.nanoTime-z)/1000000000
		val slots=X.groups.indices.toArray; println(s"blocks ${Cfg.blocks}, tables [${secs}s]; ${slots.map(m=>s"${five.indices.filter(X.groups(m).contains(_)).map(five(_).abbrev).mkString} usable on ${(0 until 40).count(c=>X.usable(m*40+c))} sets, excluding ${(0 until 40).filter(c=>X.usable(m*40+c)).map(c=>X.ban(m*40+c).map(java.lang.Long.bitCount(_)).sum).distinct.sorted.mkString(" ")}").mkString("; ")}${if(slots.length>1) s"; true pairs ${(for(a<-0 until 40;b<-40 until 80) yield if(X.clash(a)(b)==0) 1 else 0).sum}" else ""}"); System.out.flush()
		val ex=Executors.newFixedThreadPool(d("threads",1).toInt)
		val fs=(0 until jobs).map(i=>ex.submit(new Callable[Unit]{ def call()=try { val r=new Run(slots,base+i,lo,hi,wF,wA,wK,d("wB",0.5),d("wX",0.4)); r.random(46); r.near=d("harvest",2).toInt; val s0=System.nanoTime; r.anneal(moves,t0,t1); val sp=moves*1000000/((System.nanoTime-s0)/1000).max(1); val ok=r.pairs+r.bans+r.miss+r.xx+r.links==0; val e1=r.energy
			
			Core7Blocks.synchronized{ println(f"seed ${base+i} E=${r.bestE}%.2f/$e1%.2f leads=${r.n} false=${r.pairs}+${r.bans}+${r.xx} missing=${r.miss} unlinked=${r.links} calls=${r.ncall} mean=${r.meanE}%.2f acc=${100.0*r.acc/moves}%.2f%% ${sp}/s found=${r.found.size} harvest ${r.met.size}: ${r.tally.zipWithIndex.filter(_._1>0).map(x=>s"${x._2}x${x._1}").mkString(" ")} [${secs}s]"); System.out.flush() } } catch { case t:Throwable=>t.printStackTrace() } }))
		fs.foreach(_.get); ex.shutdown() }
}
