import T._
import java.util.SplittableRandom
import java.util.concurrent._

/** Tables for single leads (lead head*7+method) against leads in all three parts (orbit*7+method) */
object R { import V.{hs,sets,link,setOf,lm,runs}
	val NR=N*NM; val keys=Array.tabulate(NR)(l=>rows(l/NM,five(l%NM).abbrev)); val WR=(NR+63)/64
	val hit:Array[Array[Int]]={ val by=new Array[List[Int]](1<<24); for(l<-0 until NL;k<-leadKeys(l)) by(k)=l::(if(by(k)==null) Nil else by(k)); keys.map(_.flatMap(k=>if(by(k)==null) Nil else by(k)).distinct) }
	val same:Array[Array[Long]]={ val by=new Array[List[Int]](1<<24); for(l<-0 until NR;k<-keys(l)) by(k)=l::(if(by(k)==null) Nil else by(k)); keys.map{ks=>val w=new Array[Long](WR); for(k<-ks;x<-by(k)) w(x>>6)|=1L<<(x&63); w} }
	def clash(a:Int,b:Int)=((same(a)(b>>6)>>>(b&63))&1).toInt
	val home=orb(lhIx((1 to 8).toList)); val NI=344
	val workR=Array.tabulate(NR)(l=>(1 until 8).map(p=>(l%NM)*49+(lh(l/NM)(p)-2)*7+p-1).toArray)
	/** work done by a lead rung in every part, with the lead with 5678 at home as item 343 */
	val workO=Array.tabulate(NL)(l=>((0 until 3).flatMap(j=>workR(lhOf(l/NM)(j)*NM+l%NM)).distinct++(if(l/NM==home) Seq(343) else Nil)).toArray)
	val groups=sys.props.getOrElse("groups","EL,CSY").split(",").map(_.map(c=>names.indexOf(c)).toArray)
}

/** Anneals an exact three part main block with courses singled into each part which are the same in two parts and different in the third */
object Free { import V.{hs,sets,link,setOf,lm,runs,om,oruns}; import R._; import Core7Blocks.ways
	val K=10; val E2=groups.length
	/** place in its set of the course singled in before each orbit's first lead head, or -1 */
	val linkP=Array.tabulate(40)(c=>{ val a=Array.fill(280)(-1); for(h<-0 until N if ph(h)==0){ val w=swap34(h); if(w>=0&&setOf(w/7)==c) a(orb(h))=sets(c).indexOf(w/7) }; a })
	class Sol(val n:Int,val o:Array[Int],val q:Array[Int],val d:Array[Int],val s:Array[Int],val j:Array[Int],val v:Array[Array[Int]],val w:Array[Array[Int]])
	class Run(seed:Long,lo:Int,hi:Int,wB:Double,wK:Double,var wM:Double,var wC:Double,var wBal:Double,wT:Double){ val rnd=new SplittableRandom(seed); val M=64; val wL=1.0; var t=1.0
		var n=0; var o=new Array[Int](M); var q=new Array[Int](M); var d=new Array[Int](M); val F=new Array[Int](NL); val G=new Array[Int](NL); val I=new Array[Int](NL); val A=new Array[Int](NI)
		/** course set, the part that differs, and the methods by place in the course: v in two parts and w in the other */
		var s=Array.fill(E2)(0); var jj=Array.fill(E2)(0); var v=Array.fill(E2,7)(0); var w=Array.fill(E2,7)(0); val vr=Array.fill(E2*21)(-1); var pairs=0; var miss=NI; var bans=0; var xx=0; var links=0; var music=0.0; var ncall=0
		def lead(i:Int)=o(i)*NM+q(i)/3
		def cover(u:Array[Int])={ var i=0; while(i<u.length){ if(A(u(i))==0) miss-=1; A(u(i))+=1; i+=1 } }
		def bare(u:Array[Int])={ var i=0; while(i<u.length){ A(u(i))-=1; if(A(u(i))==0) miss+=1; i+=1 } }
		def on(l:Int)={ pairs+=F(l); val b=nbr(l); var i=0; while(i<b.length){ F(b(i))+=1; i+=1 }; bans+=G(l); I(l)+=1; cover(workO(l)); music+=om(l) }
		def off(l:Int)={ val b=nbr(l); var i=0; while(i<b.length){ F(b(i))-=1; i+=1 }; pairs-=F(l); bans-=G(l); I(l)-=1; bare(workO(l)); music-=om(l) }
		def slot(e:Int,p:Int,i:Int)=(e*3+p)*7+i
		def vOn(k:Int,r:Int)={ var i=0; while(i<vr.length){ if(vr(i)>=0) xx+=clash(r,vr(i)); i+=1 }; vr(k)=r; val b=hit(r); i=0; while(i<b.length){ G(b(i))+=1; bans+=I(b(i)); i+=1 }; cover(workR(r)); music+=lm(r) }
		def vOff(k:Int)={ val r=vr(k); vr(k)= -1; var i=0; while(i<vr.length){ if(vr(i)>=0) xx-=clash(r,vr(i)); i+=1 }; val b=hit(r); i=0; while(i<b.length){ G(b(i))-=1; bans-=I(b(i)); i+=1 }; bare(workR(r)); music-=lm(r) }
		def put(e:Int,i:Int)={ var p=0; while(p<3){ vOn(slot(e,p,i),hs(sets(s(e))(p))(i)*NM+(if(p==jj(e)) w(e)(i) else v(e)(i))); p+=1 } }
		def take(e:Int,i:Int)={ var p=0; while(p<3){ vOff(slot(e,p,i)); p+=1 } }
		def lk(z:Int)=z%3==0&&seconds(z/3)
		val odd=new Array[Int](E2); var apart=0
		/** courses with no lead to be singled in from; also finds the part of the peal in which each is different */
		def unlinked={ var h0=0; var i=0; var tt=0; while(i<n){ tt+=d(i); if(o(i)==home) h0=i; i+=1 }; val T=tt%3; var u=0; var e=0; while(e<E2){ val a=linkP(s(e)); odd(e)= -1; var ph1=0; var j=0; while(odd(e)<0&&j<n){ i=h0+j; if(i>=n) i-=n; ph1+=d(i); val b=a(o(if(i+1==n) 0 else i+1)); if(b>=0&&lk(q(i))) odd(e)=(((jj(e)-b-ph1)%3+3)*T)%3; j+=1 }; if(odd(e)<0) u+=1; e+=1 }; apart=if(E2>1&&odd(0)!=odd(1)) 1 else 0; u }
		def rebuild()={ Seq(F,G,I,A).foreach(java.util.Arrays.fill(_,0)); java.util.Arrays.fill(vr,-1); pairs=0; bans=0; xx=0; miss=NI; music=0; ncall=0; for(i<-0 until n){ on(lead(i)); if(q(i)%3>0) ncall+=1 }; for(e<-0 until E2;i<-0 until 7) put(e,i); links=unlinked }
		val cnt=new Array[Int](NM)
		/** cost of keeping to one method, more so past four leads, and of an uneven share of the methods */
		def shape={ java.util.Arrays.fill(cnt,0); var c=0.0; var r=1; var i=0; while(i<n){ cnt(q(i)/3)+=3; if(i>0){ if(q(i)/3==q(i-1)/3){ c+=wC; r+=1; if(r>4) c+=wC*3 } else r=1 }; i+=1 }; i=0; while(i<vr.length){ if(vr(i)>=0) cnt(vr(i)%NM)+=1; i+=1 }; var a=0; var b=1000; i=0; while(i<NM){ if(cnt(i)>a) a=cnt(i); if(cnt(i)<b) b=cnt(i); i+=1 }; c+wBal*math.max(0.0,0.7*a-b) }
		def extra=(if(n<lo) (lo-n)*1.5 else if(n>hi) (n-hi)*1.5 else 0.0)+wL*links+wT*apart+(if(wC+wBal>0) shape else 0.0)
		def inner=pairs+wB*(bans+xx)+miss+wK*ncall-wM*music
		def energy=inner+extra; def faults=pairs+bans+xx+miss+links
		def snap=new Sol(n,o.clone,q.clone,d.clone,s.clone,jj.clone,v.map(_.clone),w.map(_.clone))
		def load(c:Sol)={ n=c.n; o=c.o.clone; q=c.q.clone; d=c.d.clone; s=c.s.clone; jj=c.j.clone; v=c.v.map(_.clone); w=c.w.map(_.clone); rebuild() }
		def random(len:Int)={ n=len; var ok=false; while(!ok){ var x=rnd.nextInt(N); val y=lhOf(orb(x))((ph(x)+1+rnd.nextInt(2))%3); var i=0; ok=true
			while(i<n&&ok){ val left=n-i; val c=(0 until NM*3).filter(z=>next(x)(z)>=0&&(left>K||ways(left-1,next(x)(z),y)>0)); if(c.isEmpty) ok=false else { val z=c(rnd.nextInt(c.length)); o(i)=orb(x); q(i)=z; val a=next(x)(z); d(i)=(ph(a)-ph(x)+3)%3; x=a; i+=1 } }; if(ok&&x!=y) ok=false }
			for(e<-0 until E2){ s(e)=rnd.nextInt(40); jj(e)=rnd.nextInt(3); for(i<-0 until 7){ v(e)(i)=groups(e)(rnd.nextInt(groups(e).length)); w(e)(i)=groups(e)(rnd.nextInt(groups(e).length)) } }; rebuild() }
		val wt=new Array[Double](NM*3); val gd=new Array[Double](NM*3); val eF=new Array[Double](300); val eB=new Array[Double](43); val eA=new Array[Double](16); val eC=new Array[Double](3); val eM=new Array[Double](NL)
		def weigh(x:Int,left:Int,yy:Int)={ var sum=0.0; var m=0; val ob=orb(x)*NM; val nx=next(x); while(m<NM){ val l=ob+m; val u=workO(l); var c=0; var g=0; while(g<u.length){ if(A(u(g))==0) c+=1; g+=1 }
			val tm=eF(F(l))*eB(G(l))*eA(c)*eM(l); var c1=0; while(c1<3){ val z=m*3+c1; val a=nx(z); val g1=if(a<0) 0.0 else ways(left-1,a,yy); val b=if(g1>0) tm*eC(c1)*g1 else 0.0; wt(z)=b; gd(z)=g1; sum+=b; c1+=1 }; m+=1 }; sum }
		val pw=new Array[Double](9)
		/** weights of every choice of methods at an empty place of course e */
		def gibbs(e:Int,i:Int,withShape:Boolean)={ val g=groups(e); val k=g.length; val b0=inner; var sum=0.0; val ov=v(e)(i); val ow=w(e)(i); var a=0; while(a<k*k){ v(e)(i)=g(a/k); w(e)(i)=g(a%k); put(e,i); pw(a)=math.exp((b0-inner-(if(withShape&&wC+wBal>0) shape else 0.0))/t); sum+=pw(a); take(e,i); a+=1 }; v(e)(i)=ov; w(e)(i)=ow; sum }
		def choose(e:Int,i:Int,sum:Double)={ val g=groups(e); val k=g.length; var r=rnd.nextDouble()*sum; var a= -1; while(r>=0&&a<k*k-1){ a+=1; r-=pw(a) }; v(e)(i)=g(a/k); w(e)(i)=g(a%k) }
		var best:Sol=null; var bestE=1e9; var nTrue=0L; var low=(1000,""); var near:Sol=null; var tot=0.0; var done=0L
		def seen()={ val f=faults; if(f<low._1){ low=(f,s"$pairs+$bans+$xx missing $miss unlinked $links leads $n"); near=snap }; if(f==0&&n>=lo&&n<=hi){ val e=energy; if(e<bestE-1e-9){ bestE=e; best=snap } } }
		def anneal(moves:Long,t0:Double,t1:Double,stop:Boolean=false)={ var mv=0L; val no=new Array[Int](K+3); val nq=new Array[Int](K+3); val nd=new Array[Int](K+3); val rl=new Array[Int](K+3); val ord=Array.range(0,7)
			while(mv<moves&& !(stop&&best!=null)){ if((mv&1023)==0){ t=t0*math.pow(t1/t0,mv.toDouble/moves); for(x<-eF.indices) eF(x)=math.exp(-x/t); for(x<-eB.indices) eB(x)=math.exp(-wB*x/t); for(x<-eA.indices) eA(x)=math.exp(x/t); eC(0)=1; eC(1)=math.exp(-wK/t)*0.5; eC(2)=math.exp(-wK/t)*0.3; for(l<-0 until NL) eM(l)=math.exp(wM*om(l)/t) }; mv+=1
				val kind=rnd.nextInt(100)
				if(kind<12){ val e=rnd.nextInt(E2); val i=rnd.nextInt(7); take(e,i); choose(e,i,gibbs(e,i,true)); put(e,i); seen() }
				else if(kind<15){ val e=rnd.nextInt(E2); val ex0=extra; val os=s(e); val oj=jj(e); val ov=v(e).clone; val ow=w(e).clone; val ns=if(rnd.nextInt(4)==0) os else rnd.nextInt(40); val nj=rnd.nextInt(3); var i=0; while(i<7){ take(e,i); i+=1 }; var lr=0.0; i=0; while(i<7){ lr-=math.log(gibbs(e,i,false)); put(e,i); i+=1 }; i=0; while(i<7){ take(e,i); i+=1 }
						s(e)=ns; jj(e)=nj; i=0; while(i<7){ val z=gibbs(e,i,false); lr+=math.log(z); choose(e,i,z); put(e,i); i+=1 }; val l0=links; val a0=apart; val od=odd.clone; links=unlinked; if(math.log(rnd.nextDouble())<lr+(ex0-extra)/t) seen() else { i=0; while(i<7){ take(e,i); i+=1 }; s(e)=os; jj(e)=oj; v(e)=ov; w(e)=ow; i=0; while(i<7){ put(e,i); i+=1 }; links=l0; apart=a0; System.arraycopy(od,0,odd,0,E2) } }
				else { val i=rnd.nextInt(n); val k=1+rnd.nextInt(K); val k2=k+(rnd.nextInt(8) match { case 0=> -1; case 1=>1; case 2=> -2; case 3=>2; case _=>0 })
					if(k2>=1&&k2<=K&&k<n&&n-k+k2<=M-2){ var sh=0; var j=0; while(j<k){ sh+=d((i+j)%n); j+=1 }; var tt=0; j=0; while(j<n){ tt+=d(j); j+=1 }; val turn=if(rnd.nextInt(4)==0) 1+rnd.nextInt(2) else 0
						val x0=lhOf(o(i))(0); val end=o((i+k)%n); val y=lhOf(end)((sh+turn)%3); val y0=lhOf(end)(sh%3)
						if((tt+turn)%3!=0&&ways(k2,x0,y)>0){ val ex0=extra; val o0=o; val q0=q; val d0=d; val n0=n; val l0=links; val c0=ncall; val a0=apart; val od=odd.clone
							j=0; while(j<k){ rl(j)=lead((i+j)%n); if(q((i+j)%n)%3>0) ncall-=1; off(rl(j)); j+=1 }
							var lr=0.0; var x=x0; j=0; while(j<k){ val z=q((i+j)%n); lr-=math.log(weigh(x,k-j,y0)/gd(z)); on(rl(j)); x=next(x)(z); j+=1 }; j=0; while(j<k){ off(rl(j)); j+=1 }
							x=x0; j=0; while(j<k2){ val sum=weigh(x,k2-j,y); var u=rnd.nextDouble()*sum; var z= -1; var h=0; while(h<NM*3&&u>=0){ if(wt(h)>0){ z=h; u-=wt(h) }; h+=1 }; lr+=math.log(sum/gd(z)); no(j)=orb(x); nq(j)=z; val a=next(x)(z); nd(j)=(ph(a)-ph(x)+3)%3; on(no(j)*NM+z/3); if(z%3>0) ncall+=1; x=a; j+=1 }
							val oo=new Array[Int](M); val qq=new Array[Int](M); val dd=new Array[Int](M); j=0; while(j<k2){ oo(j)=no(j); qq(j)=nq(j); dd(j)=nd(j); j+=1 }; j=k; while(j<n){ val a=(i+j)%n; oo(j-k+k2)=o(a); qq(j-k+k2)=q(a); dd(j-k+k2)=d(a); j+=1 }
							o=oo; q=qq; d=dd; n=n-k+k2; links=unlinked
							if(math.log(rnd.nextDouble())<lr+(ex0-extra)/t) seen() else { j=0; while(j<k2){ off(oo(j)*NM+qq(j)/3); j+=1 }; o=o0; q=q0; d=d0; n=n0; links=l0; ncall=c0; apart=a0; System.arraycopy(od,0,odd,0,E2); j=0; while(j<k){ on(rl(j)); j+=1 } } } } }
				val f=faults; tot+=f; if(f==0) nTrue+=1 }; done=mv
			this }
		/** the whole peal from the lead with 5678 at home */
		def text={ val st=(0 until n).find(i=>o(i)==home).getOrElse(0); val sb=new StringBuilder; val T=(0 until n).map(d(_)).sum%3; var p=((ph(lhIx((1 to 8).toList))+(if(odd(0)>=0) (odd(0)+1)*T else 0))%3+3)%3
			for(part<-0 until 3){ val left=scala.collection.mutable.Set(0 until E2:_*); for(j<-0 until n){ val i=(st+j)%n; val h=lhOf(o(i))(p); val z=q(i); sb.append(five(z/3).abbrev); val nx=next(h)(z); require(orb(nx)==o((i+1)%n)); p=ph(nx)
				val sw=if(lk(z)) swap34(nx) else -1; left.find(e=>sw>=0&&setOf(sw/7)==s(e)) match { case Some(e)=>{ val at=(0 until 21).map(k=>vr(e*21+k)).map(r=>r/NM->r%NM).toMap; sb.append("' ["); var y=sw; for(_<-0 until 7){ val m=at(y); sb.append(five(m).abbrev); y=next(y)(m*3) }; require(y==sw); sb.append("]' "); left-=e }; case None=>{ sb.append(calls(z%3)); if(z%3>0) sb.append(" ") } } }; sb.append("| "); if(left.nonEmpty) sb.append("UNLINKED ") }
			sb.toString }
		def check()={ val a=(pairs,bans,xx,miss,links,ncall); val m=music; rebuild(); require(a==(pairs,bans,xx,miss,links,ncall)&&math.abs(m-music)<1e-6,s"counters $a against ${(pairs,bans,xx,miss,links,ncall)}") }
		def runCount=(0 until n).map(i=>oruns(lead(i))).sum+vr.map(runs(_)).sum
	}
	def main(a:Array[String]):Unit={ val z=System.nanoTime; val g=a.map(_.split("=")).filter(_.length==2).map(x=>x(0)->x(1)).toMap; def dd(k:String,v:Double)=g.get(k).map(_.toDouble).getOrElse(v); def secs=(System.nanoTime-z)/1000000000
		val moves=dd("moves",1e6).toLong; val ex=Executors.newFixedThreadPool(dd("threads",1).toInt); val seed=dd("seed",1).toLong; val limit=dd("limit",50); require(home*NM<NL); println(s"tables [${secs}s]"); System.out.flush()
		val fs=(0 until dd("jobs",20).toInt).map(i=>ex.submit(new Callable[Unit]{ def call()=if(secs<limit) try { val r=new Run(seed+i,dd("lo",39).toInt,dd("hi",41).toInt,dd("wB",0.5),dd("wK",0.02),dd("wM",0),dd("wC",0),dd("wBal",0),dd("wT",0.5)); r.random(40); val s0=System.nanoTime; r.anneal(moves,dd("t0",0.8),dd("t1",0.25),true); val sp=r.done*1000000/((System.nanoTime-s0)/1000); r.check()
			Free.synchronized{ println(f"seed ${seed+i} mean ${r.tot/r.done}%.1f nearest ${r.low._1}: ${r.low._2} apart ${r.apart} true ${r.nTrue} ${sp}/s [${secs}s]"); r.load(if(r.best!=null) r.best else r.near); if(r.best!=null) println(f"TRUE apart ${r.apart} length ${(r.n+7*E2)*96} music ${r.music}%.1f runs ${r.runCount} E ${r.bestE}%.2f"); if(r.low._1<=dd("show",2)) println("  "+r.text); System.out.flush() }
			if(r.best!=null) for(k<-0 until dd("pol",3).toInt){ val b=r.best; r.wM=dd("pM",0.03); r.wC=dd("pC",0.05); r.wBal=dd("pB",0.05); r.best=null; r.bestE=1e9; r.nTrue=0; r.load(b); r.anneal(dd("pmoves",1e6).toLong,dd("p0",0.3),dd("p1",0.12)); if(r.best==null) r.best=b; r.load(r.best); r.check()
				Free.synchronized{ println(f"POLISHED apart ${r.apart} seed ${seed+i} round $k length ${(r.n+7*E2)*96} music ${r.music}%.1f runs ${r.runCount} true ${r.nTrue} E ${r.bestE}%.2f [${secs}s]"); println("  "+r.text); System.out.flush() } } } catch { case t:Throwable=>t.printStackTrace() } }))
		fs.foreach(_.get); ex.shutdown() }
}
