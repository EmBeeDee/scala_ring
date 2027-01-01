import T._
import java.util.SplittableRandom
import java.util.concurrent._

/** Anneals a three part peal from rounds with part end 34256 or 42356, called the same in every part, whose first two parts are the same and whose third may ring other methods with the same lead ends */
object Vary { import V.{lm,runs}; import R.{NR,keys,workR}; import Core7Blocks.ways
	val K=10; val M=80; val rounds=lhIx((1 to 8).toList)
	val nb:Array[Array[Int]]={ val by=new Array[List[Int]](1<<24); for(l<-0 until NR;k<-keys(l)) by(k)=l::(if(by(k)==null) Nil else by(k)); keys.zipWithIndex.map{case(ks,l)=>ks.flatMap(by(_)).distinct.filter(_!=l) } }
	/** methods which may stand in for each other */
	val kin:Array[Array[Int]]=Array.tabulate(NM)(m=>(0 until NM).filter(k=>(0 until N).forall(h=>(0 until 3).forall(c=>next(h)(m*3+c)==next(h)(k*3+c)))).toArray)
	/** weight of each piece of work: the three working bells share one */
	class Sol(val n:Int,val h:Array[Int],val z:Array[Int],val w:Array[Int])
	class Run(seed:Long,turn:Int,lo:Int,hi:Int,wF:Double,wR:Double,wK:Double,var wV:Double,var wS:Double,var wM:Double,var wC:Double,var wBal:Double,val start:Int=lhIx((1 to 8).toList)){ val rnd=new SplittableRandom(seed); var t=1.0
		val p1=if(turn==1) pe else mulP(pe)(pe); val p2=mulP(p1)(p1); val a1=Array.tabulate(N)(h=>mulP(p1)(h/7)*7+h%7); val a2=Array.tabulate(N)(h=>mulP(p2)(h/7)*7+h%7); val end=a1(start); val mu=if(start==rounds) lm else { val iv=inv(start/7); Array.tabulate(NR)(r=>lm((mulP(iv)(r/NM/7)*7+r/NM%7)*NM+r%NM)) }; val ru=if(start==rounds) runs else { val iv=inv(start/7); Array.tabulate(NR)(r=>runs((mulP(iv)(r/NM/7)*7+r/NM%7)*NM+r%NM)) }
		val wi=Array.tabulate(343)(i=>if((i/7)%7+2>=5) 1.0 else wR)
		var n=0; var h=new Array[Int](M); var z=new Array[Int](M); var w=new Array[Int](M); val F=new Array[Int](NR); val I=new Array[Int](NR); val A=new Array[Int](343); val cnt=new Array[Int](NM); var pairs=0; var miss=343; var lack=wi.sum; var music=0.0
		def on(r:Int)={ pairs+=F(r)+I(r)*32; val b=nb(r); var i=0; while(i<b.length){ F(b(i))+=1; i+=1 }; I(r)+=1; val u=workR(r); i=0; while(i<7){ if(A(u(i))==0){ miss-=1; lack-=wi(u(i)) }; A(u(i))+=1; i+=1 }; cnt(r%NM)+=1; music+=mu(r) }
		def off(r:Int)={ val b=nb(r); var i=0; while(i<b.length){ F(b(i))-=1; i+=1 }; I(r)-=1; pairs-=F(r)+I(r)*32; val u=workR(r); i=0; while(i<7){ A(u(i))-=1; if(A(u(i))==0){ miss+=1; lack+=wi(u(i)) }; i+=1 }; cnt(r%NM)-=1; music-=mu(r) }
		def put(x:Int,m:Int,k:Int)={ on(x*NM+m); on(a1(x)*NM+m); on(a2(x)*NM+k) }
		def take(x:Int,m:Int,k:Int)={ off(x*NM+m); off(a1(x)*NM+m); off(a2(x)*NM+k) }
		def rebuild()={ Seq(F,I,A,cnt).foreach(java.util.Arrays.fill(_,0)); pairs=0; miss=343; lack=wi.sum; music=0; for(i<-0 until n) put(h(i),z(i)/3,w(i)) }
		var varied=0; var parts=0; var ncall=0
		def extra={ varied=0; parts=0; ncall=0; var c=0.0; var i=0; var r1=0; var r2=0; while(i<n){ val a=z(i)/3; if(a!=w(i)){ varied+=1; if(i==0||z(i-1)/3==w(i-1)) parts+=1 }; if(z(i)%3>0) ncall+=1; if(i>0){ if(a==z(i-1)/3){ c+=2*wC; r1+=1; if(r1>=4) c+=6*wC } else r1=0; if(w(i)==w(i-1)){ c+=wC; r2+=1; if(r2>=4) c+=3*wC } else r2=0 }; i+=1 }
			if(wBal>0){ var a=0; var b=1000; i=0; while(i<NM){ if(cnt(i)>a) a=cnt(i); if(cnt(i)<b) b=cnt(i); i+=1 }; c+=wBal*math.max(0.0,0.7*a-b) }
			c+wV*varied+wS*parts+wK*ncall+(if(n<lo) (lo-n)*1.5 else if(n>hi) (n-hi)*1.5 else 0.0) }
		def energy=wF*pairs+lack-wM*music+extra
		def snap=new Sol(n,h.clone,z.clone,w.clone)
		def load(s:Sol)={ n=s.n; h=s.h.clone; z=s.z.clone; w=s.w.clone; rebuild() }
		def random(len:Int)={ n=len; var ok=false; while(!ok){ var x=start; var i=0; ok=true; while(i<n&&ok){ val left=n-i; val c=(0 until NM*3).filter(q=>next(x)(q)>=0&&(left>K||ways(left-1,next(x)(q),end)>0)); if(c.isEmpty) ok=false else { h(i)=x; z(i)=c(rnd.nextInt(c.length)); w(i)=z(i)/3; x=next(x)(z(i)); i+=1 } }; if(x!=end) ok=false }; rebuild() }
		val gd=new Array[Double](3); val wt=new Array[Double](NM*3); val pw=Array.ofDim[Double](NM,NM); val pm=new Array[Double](NM); var sum=0.0
		/** new work in a lead given to all three parts, or to the first two, or to the third alone */
		def gain(r:Int,least:Int)={ val u=workR(r); var g=0.0; var i=0; while(i<7){ if(A(u(i))==0&&(u(i)/7)%7+2<=least) g+=wi(u(i)); i+=1 }; g }
		def weigh(x:Int,left:Int,y:Int)={ sum=0; val nx=next(x); val x1=a1(x)*NM; val x2=a2(x)*NM; var m=0; while(m<NM){ val r=x*NM+m; val b=gain(r,8)+gain(x1+m,4)-wF*(F(r)+F(x1+m)+32*(I(r)+I(x1+m)))+wM*(mu(r)+mu(x1+m)); val k=kin(m); var s=0.0; var j=0; while(j<k.length){ val q=x2+k(j); val v=math.exp(math.max(-600.0,(b-wF*(F(q)+32*I(q))+wM*mu(q)+(if(k(j)==m) gain(q,4) else gain(q,8)-wV-0.5*wS))/t)); pw(m)(j)=v; s+=v; j+=1 }; pm(m)=s
			var c=0; while(c<3){ val a=nx(m*3+c); val g=if(a<0) 0.0 else ways(left-1,a,y); val v=if(g>0) s*gd(c)*g else 0.0; wt(m*3+c)=v; sum+=v; c+=1 }; m+=1 }; sum }
		def logp(q:Int,k:Int)={ val m=q/3; math.log(wt(q)/sum)+math.log(pw(m)(kin(m).indexOf(k))/pm(m)) }
		var pq=0; var pk=0
		def pick()={ var u=rnd.nextDouble()*sum; pq= -1; var q=0; while(q<NM*3&&u>=0){ if(wt(q)>0){ pq=q; u-=wt(q) }; q+=1 }; val m=pq/3; u=rnd.nextDouble()*pm(m); var j= -1; while(u>=0&&j<kin(m).length-1){ j+=1; u-=pw(m)(j) }; pk=kin(m)(j) }
		var best:Sol=null; var bestE=1e9; var nTrue=0L; var done=0L; var tot=0.0; var low=(1e9,""); var near:Sol=null
		def anneal(moves:Long,t0:Double,t1:Double,stop:Boolean)={ var e=energy; var mv=0L; val nh=new Array[Int](K); val nz=new Array[Int](K); val nw=new Array[Int](K)
			while(mv<moves&& !(stop&&best!=null)){ if((mv&1023)==0){ t=t0*math.pow(t1/t0,mv.toDouble/moves); gd(0)=1; gd(1)=0.5*math.exp(-wK/t); gd(2)=0.3*math.exp(-wK/t); if((mv&0xfffff)==0){ rebuild(); e=energy } }; mv+=1; var moved=false
				if(rnd.nextInt(4)==0){ val i=rnd.nextInt(n); val x=h(i); val m0=z(i)/3; val c=z(i)%3; val k0=w(i); take(x,m0,k0); val y=next(x)(z(i)); val kk=kin(m0); val s=kk.length; val m1=kk(rnd.nextInt(s)); val k1=kk(rnd.nextInt(s)); put(x,m1,k1); z(i)=m1*3+c; w(i)=k1; val ne=energy; if(ne<=e||rnd.nextDouble()<math.exp((e-ne)/t)){ e=ne; moved=true } else { take(x,m1,k1); put(x,m0,k0); z(i)=m0*3+c; w(i)=k0 } }
				else { val i=rnd.nextInt(n); val k=1+rnd.nextInt(K); val k2=k+(rnd.nextInt(8) match { case 0=> -1; case 1=>1; case 2=> -2; case 3=>2; case _=>0 })
					if(k2>=1&&k2<=K&&i+k<=n&&n-k+k2<M-1){ val x0=h(i); val y=if(i+k<n) h(i+k) else end; if(ways(k2,x0,y)>0){ var j=0; while(j<k){ take(h(i+j),z(i+j)/3,w(i+j)); j+=1 }
						var lr=0.0; j=0; while(j<k){ weigh(h(i+j),k-j,y); lr+=logp(z(i+j),w(i+j)); put(h(i+j),z(i+j)/3,w(i+j)); j+=1 }; j=0; while(j<k){ take(h(i+j),z(i+j)/3,w(i+j)); j+=1 }
						var x=x0; j=0; while(j<k2){ weigh(x,k2-j,y); pick(); lr-=logp(pq,pk); nh(j)=x; nz(j)=pq; nw(j)=pk; put(x,pq/3,pk); x=next(x)(pq); j+=1 }
						val h0=h; val z0=z; val w0=w; val n0=n; h=h0.clone; z=z0.clone; w=w0.clone; if(k!=k2){ System.arraycopy(h0,i+k,h,i+k2,n-i-k); System.arraycopy(z0,i+k,z,i+k2,n-i-k); System.arraycopy(w0,i+k,w,i+k2,n-i-k); n=n-k+k2 }; System.arraycopy(nh,0,h,i,k2); System.arraycopy(nz,0,z,i,k2); System.arraycopy(nw,0,w,i,k2)
						val ne=energy; if(math.log(rnd.nextDouble())<(e-ne)/t+lr){ e=ne; moved=true } else { j=0; while(j<k2){ take(nh(j),nz(j)/3,nw(j)); j+=1 }; h=h0; z=z0; w=w0; n=n0; j=0; while(j<k){ put(h(i+j),z(i+j)/3,w(i+j)); j+=1 } } } } }
				val f=pairs/3.0+lack; tot+=f; if(pairs+miss==0) nTrue+=1
				if(moved){ if(f<low._1-1e-9){ extra; low=(f,s"false $pairs missing $miss leads $n varied $varied in $parts"); near=snap }; if(pairs+miss==0&&n>=lo&&n<=hi&&e<bestE-1e-9){ bestE=e; best=snap } } }
			done=mv; this }
		def text={ val sb=new StringBuilder; for(p<-0 until 3){ var i=0; while(i<n){ val v=z(i)/3!=w(i); if(v&&(i==0||z(i-1)/3==w(i-1))) sb.append("["); sb.append(five(if(p==2) w(i) else z(i)/3).abbrev); if(v&&(i==n-1||z(i+1)/3==w(i+1))) sb.append("]"); sb.append(calls(z(i)%3)); if(z(i)%3>0) sb.append(" "); i+=1 }; sb.append("| ") }; sb.toString }
		def check()={ val a=(pairs,miss); val m=music; rebuild(); require(a==(pairs,miss)&&math.abs(m-music)<1e-6,s"counters $a against ${(pairs,miss)}") }
		def runCount=(0 until n).map(i=>ru(h(i)*NM+z(i)/3)+ru(a1(h(i))*NM+z(i)/3)+ru(a2(h(i))*NM+w(i))).sum
		def sum1={ extra; f"length ${n*96} varied $varied in $parts calls ${3*ncall} music $music%.1f runs $runCount balance ${100*cnt.min/cnt.max} E $bestE%.2f true $nTrue" }
	}
	def main(a:Array[String]):Unit={ val z=System.nanoTime; val g=a.map(_.split("=")).filter(_.length==2).map(x=>x(0)->x(1)).toMap; def dd(k:String,v:Double)=g.get(k).map(_.toDouble).getOrElse(v); def secs=(System.nanoTime-z)/1000000000
		val moves=dd("moves",1e6).toLong; val ex=Executors.newFixedThreadPool(dd("threads",1).toInt); val seed=dd("seed",1).toLong; val limit=dd("limit",45); println(s"methods which may stand in: ${kin.map(_.map(five(_).abbrev).mkString).distinct.mkString(" ")}, clashes a lead ${nb.map(_.length).sum/NR} [${secs}s]"); System.out.flush()
		val fs=(0 until dd("jobs",50).toInt).map(i=>ex.submit(new Callable[Unit]{ def call()=if(secs<limit) try { val r=new Run(seed+i,1+((seed+i)%2).toInt,dd("lo",53).toInt,dd("hi",55).toInt,dd("wF",0.33),dd("wR",0.34),dd("wK",0.02),dd("wV",0.05),dd("wS",0.1),dd("wM",0),dd("wC",0),dd("wBal",0)); r.random(54); val s0=System.nanoTime; r.anneal(moves,dd("t0",0.6),dd("t1",0.2),true); val sp=r.done*1000000/((System.nanoTime-s0)/1000); r.check()
			Vary.synchronized{ println(f"seed ${seed+i} mean ${r.tot/r.done}%.1f nearest ${r.low._1}%.2f: ${r.low._2} ${sp}/s [${secs}s]"); if(r.best!=null||r.low._1<=dd("show",0)){ r.load(if(r.best!=null) r.best else r.near); println((if(r.best!=null) "TRUE " else "near ")+r.sum1); println("  "+r.text) }; System.out.flush() }
			if(r.best!=null) for(k<-0 until dd("pol",3).toInt){ val b=r.best; r.wM=dd("pM",0.03); r.wC=dd("pC",0.03); r.wBal=dd("pB",0.05); r.wV=dd("pV",0.05); r.wS=dd("pS",0.15); r.best=null; r.bestE=1e9; r.nTrue=0; r.load(b); r.anneal(dd("pmoves",1e6).toLong,dd("p0",0.25),dd("p1",0.1),false); if(r.best==null) r.best=b; r.load(r.best); r.check(); Vary.synchronized{ println(s"POLISHED seed ${seed+i} round $k ${r.sum1} [${secs}s]"); println("  "+r.text); System.out.flush() } } } catch { case t:Throwable=>t.printStackTrace() } }))
		fs.foreach(_.get); ex.shutdown() }
}
