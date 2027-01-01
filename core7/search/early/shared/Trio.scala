import T._
import java.util.SplittableRandom
import java.util.concurrent._

/** Anneals a three part peal from rounds with part end 34256 or 42356, called the same in every part, whose parts may ring other methods with the same lead ends: London and Lessness the same in the first two parts, and Cambridge, Superlative and Yorkshire as they like */
object Trio { var free=true; var wT=0.0; var ref= -1; import V.{lm,runs}; import R.{NR,keys,workR}; import Core7Blocks.ways
	val K=10; val M=80; val rounds=lhIx((1 to 8).toList)
	val nb:Array[Array[Int]]={ val by=new Array[List[Int]](1<<24); for(l<-0 until NR;k<-keys(l)) by(k)=l::(if(by(k)==null) Nil else by(k)); keys.zipWithIndex.map{case(ks,l)=>ks.flatMap(by(_)).distinct.filter(_!=l) } }
	/** methods which may stand in for each other */
	val kin:Array[Array[Int]]=Array.tabulate(NM)(m=>(0 until NM).filter(k=>(0 until N).forall(h=>(0 until 3).forall(c=>next(h)(m*3+c)==next(h)(k*3+c)))).toArray)
	/** the methods of parts 2 and 3, as one number, which may go with each method of part 1 */
	lazy val pair:Array[Array[Int]]=Array.tabulate(NM)(m=>(for(a<-kin(m);b<-kin(m) if a==m||(free&&kin(m).length==3)) yield a*NM+b))
	/** weight of each piece of work: the three working bells share one */
	class Sol(val n:Int,val h:Array[Int],val z:Array[Int],val w:Array[Int],val df:Int=0,val dl:Int=0,val dh:Array[Int]=Array(),val dq:Array[Int]=Array())
	/** ref: the lead head the music is counted from, when it is not the start of the block */
	class Run(seed:Long,turn:Int,lo:Int,hi:Int,wF:Double,wR:Double,wK:Double,var wV:Double,var wS:Double,var wM:Double,var wC:Double,var wBal:Double,val start:Int=lhIx((1 to 8).toList)){ val rnd=new SplittableRandom(seed); var t=1.0
		val p1=if(turn==1) pe else mulP(pe)(pe); val p2=mulP(p1)(p1); val a1=Array.tabulate(N)(h=>mulP(p1)(h/7)*7+h%7); val a2=Array.tabulate(N)(h=>mulP(p2)(h/7)*7+h%7); val end=a1(start); val from=if(ref>=0) ref else start; val mu=if(from==rounds) lm else { val iv=inv(from/7); Array.tabulate(NR)(r=>lm((mulP(iv)(r/NM/7)*7+r/NM%7)*NM+r%NM)) }; val ru=if(from==rounds) runs else { val iv=inv(from/7); Array.tabulate(NR)(r=>runs((mulP(iv)(r/NM/7)*7+r/NM%7)*NM+r%NM)) }
		val wi=Array.tabulate(343)(i=>if((i/7)%7+2>=5) 1.0 else wR)
		var n=0; var h=new Array[Int](M); var z=new Array[Int](M); var w=new Array[Int](M); val F=new Array[Int](NR); val I=new Array[Int](NR); val A=new Array[Int](343); val cnt=new Array[Int](NM); var pairs=0; var miss=343; var lack=wi.sum; var music=0.0
		def on(r:Int)={ pairs+=F(r)+I(r)*32; val b=nb(r); var i=0; while(i<b.length){ F(b(i))+=1; i+=1 }; I(r)+=1; val u=workR(r); i=0; while(i<7){ if(A(u(i))==0){ miss-=1; lack-=wi(u(i)) }; A(u(i))+=1; i+=1 }; cnt(r%NM)+=1; music+=mu(r) }
		def off(r:Int)={ val b=nb(r); var i=0; while(i<b.length){ F(b(i))-=1; i+=1 }; I(r)-=1; pairs-=F(r)+I(r)*32; val u=workR(r); i=0; while(i<7){ A(u(i))-=1; if(A(u(i))==0){ miss+=1; lack+=wi(u(i)) }; i+=1 }; cnt(r%NM)-=1; music-=mu(r) }
		def put(x:Int,m:Int,k:Int)={ on(x*NM+m); on(a1(x)*NM+k/NM); on(a2(x)*NM+k%NM) }
		def take(x:Int,m:Int,k:Int)={ off(x*NM+m); off(a1(x)*NM+k/NM); off(a2(x)*NM+k%NM) }
		def plain(i:Int)=w(i)==z(i)/3*(NM+1)
		def rebuild()={ Seq(F,I,A,cnt).foreach(java.util.Arrays.fill(_,0)); pairs=0; miss=343; lack=wi.sum; music=0; for(i<-0 until n) put(h(i),z(i)/3,w(i)) }
		var varied=0; var parts=0; var ncall=0
		def extra={ varied=0; parts=0; ncall=0; var c=0.0; var i=0; var r1=0; var r2=0; var r3=0; while(i<n){ if(!plain(i)){ varied+=1; if(i==0||plain(i-1)) parts+=1 }; if(z(i)%3>0) ncall+=1; if(i>0){ if(z(i)/3==z(i-1)/3){ r1+=1; c+=(if(r1>=4) 4 else 1)*wC } else r1=0; if(w(i)/NM==w(i-1)/NM){ r2+=1; c+=(if(r2>=4) 4 else 1)*wC } else r2=0; if(w(i)%NM==w(i-1)%NM){ r3+=1; c+=(if(r3>=4) 4 else 1)*wC } else r3=0 }; i+=1 }
			if(wBal>0){ var a=0; var b=1000; i=0; while(i<NM){ if(cnt(i)>a) a=cnt(i); if(cnt(i)<b) b=cnt(i); i+=1 }; c+=wBal*math.max(0.0,0.7*a-b) }
			c+wV*varied+wS*parts+wK*ncall+(if(n<lo) (lo-n)*1.5 else if(n>hi) (n-hi)*1.5 else 0.0) }
		def energy=wF*pairs+lack-wM*music+extra
		def snap=new Sol(n,h.clone,z.clone,w.clone)
		def load(s:Sol)={ n=s.n; h=s.h.clone; z=s.z.clone; w=s.w.clone; rebuild() }
		def random(len:Int)={ n=len; var ok=false; while(!ok){ var x=start; var i=0; ok=true; while(i<n&&ok){ val left=n-i; val c=(0 until NM*3).filter(q=>next(x)(q)>=0&&(left>K||ways(left-1,next(x)(q),end)>0)); if(c.isEmpty) ok=false else { h(i)=x; z(i)=c(rnd.nextInt(c.length)); w(i)=z(i)/3*(NM+1); x=next(x)(z(i)); i+=1 } }; if(x!=end) ok=false }; rebuild() }
		val gd=new Array[Double](3); val wt=new Array[Double](NM*3); val pw=Array.ofDim[Double](NM,9); val pm=new Array[Double](NM); var sum=0.0
		/** new work in a lead given to all three parts, or to the first two, or to the third alone */
		def gain(r:Int,least:Int)={ val u=workR(r); var g=0.0; var i=0; while(i<7){ if(A(u(i))==0&&(u(i)/7)%7+2<=least) g+=wi(u(i)); i+=1 }; g }
		def weigh(x:Int,left:Int,y:Int)={ sum=0; val nx=next(x); val x1=a1(x)*NM; val x2=a2(x)*NM; var m=0; while(m<NM){ val r=x*NM+m; val b=gain(r,8)-wF*(F(r)+32*I(r))+wM*mu(r); val k=pair(m); var s=0.0; var j=0; while(j<k.length){ val m1=k(j)/NM; val m2=k(j)%NM; val q1=x1+m1; val q2=x2+m2
				val v=math.exp(math.max(-600.0,(b-wF*(F(q1)+F(q2)+32*(I(q1)+I(q2)))+wM*(mu(q1)+mu(q2))+gain(q1,if(m1==m) 4 else 8)+gain(q2,if(m2==m||m2==m1) 4 else 8)-(if(m1==m&&m2==m) 0.0 else wV+0.5*wS))/t)); pw(m)(j)=v; s+=v; j+=1 }; pm(m)=s
			var c=0; while(c<3){ val a=nx(m*3+c); val g=if(a<0) 0.0 else ways(left-1,a,y); val v=if(g>0) s*gd(c)*g else 0.0; wt(m*3+c)=v; sum+=v; c+=1 }; m+=1 }; sum }
		def logp(q:Int,k:Int)={ val m=q/3; math.log(wt(q)/sum)+math.log(pw(m)(pair(m).indexOf(k))/pm(m)) }
		var pq=0; var pk=0
		def pick()={ var u=rnd.nextDouble()*sum; pq= -1; var q=0; while(q<NM*3&&u>=0){ if(wt(q)>0){ pq=q; u-=wt(q) }; q+=1 }; val m=pq/3; u=rnd.nextDouble()*pm(m); var j= -1; while(u>=0&&j<pair(m).length-1){ j+=1; u-=pw(m)(j) }; pk=pair(m)(j) }
		var best:Sol=null; var bestE=1e9; var nTrue=0L; var done=0L; var tot=0.0; var low=(1e9,""); var near:Sol=null
		def allowed(i:Int,k:Int)=true; def shifted(i:Int,k:Int,k2:Int):Unit={}; def fits=n>=lo&&n<=hi; def other(e:Double)=e; val hasOther=false
		def anneal(moves:Long,t0:Double,t1:Double,stop:Boolean)={ var e=energy; var mv=0L; val nh=new Array[Int](K); val nz=new Array[Int](K); val nw=new Array[Int](K)
			while(mv<moves&& !(stop&&best!=null)){ if((mv&1023)==0){ t=t0*math.pow(t1/t0,mv.toDouble/moves); gd(0)=1; gd(1)=0.5*math.exp(-wK/t); gd(2)=0.3*math.exp(-wK/t); if((mv&0xfffff)==0){ rebuild(); e=energy } }; mv+=1; var moved=false
				if(hasOther&&rnd.nextInt(8)==0){ val ne=other(e); moved=ne!=e; e=ne } else if(rnd.nextInt(4)==0){ val i=rnd.nextInt(n); if(allowed(i,1)){ val x=h(i); val m0=z(i)/3; val c=z(i)%3; val k0=w(i); take(x,m0,k0); val y=next(x)(z(i)); val kk=kin(m0); val m1=kk(rnd.nextInt(kk.length)); val k1=pair(m1)(rnd.nextInt(pair(m1).length)); put(x,m1,k1); z(i)=m1*3+c; w(i)=k1; val ne=energy; if(ne<=e||rnd.nextDouble()<math.exp((e-ne)/t)){ e=ne; moved=true } else { take(x,m1,k1); put(x,m0,k0); z(i)=m0*3+c; w(i)=k0 } } }
				else { val i=rnd.nextInt(n); val k=1+rnd.nextInt(K); val k2=k+(rnd.nextInt(8) match { case 0=> -1; case 1=>1; case 2=> -2; case 3=>2; case _=>0 })
					if(k2>=1&&k2<=K&&i+k<=n&&n-k+k2<M-1&&allowed(i,k)){ val x0=h(i); val y=if(i+k<n) h(i+k) else end; if(ways(k2,x0,y)>0){ var j=0; while(j<k){ take(h(i+j),z(i+j)/3,w(i+j)); j+=1 }
						var lr=0.0; j=0; while(j<k){ weigh(h(i+j),k-j,y); lr+=logp(z(i+j),w(i+j)); put(h(i+j),z(i+j)/3,w(i+j)); j+=1 }; j=0; while(j<k){ take(h(i+j),z(i+j)/3,w(i+j)); j+=1 }
						var x=x0; j=0; while(j<k2){ weigh(x,k2-j,y); pick(); lr-=logp(pq,pk); nh(j)=x; nz(j)=pq; nw(j)=pk; put(x,pq/3,pk); x=next(x)(pq); j+=1 }
						val h0=h; val z0=z; val w0=w; val n0=n; h=h0.clone; z=z0.clone; w=w0.clone; if(k!=k2){ System.arraycopy(h0,i+k,h,i+k2,n-i-k); System.arraycopy(z0,i+k,z,i+k2,n-i-k); System.arraycopy(w0,i+k,w,i+k2,n-i-k); n=n-k+k2 }; System.arraycopy(nh,0,h,i,k2); System.arraycopy(nz,0,z,i,k2); System.arraycopy(nw,0,w,i,k2); shifted(i,k,k2)
						val ne=energy; if(math.log(rnd.nextDouble())<(e-ne)/t+lr){ e=ne; moved=true } else { j=0; while(j<k2){ take(nh(j),nz(j)/3,nw(j)); j+=1 }; h=h0; z=z0; w=w0; n=n0; shifted(i,k2,k); j=0; while(j<k){ put(h(i+j),z(i+j)/3,w(i+j)); j+=1 } } } } }
				val f=pairs/3.0+lack; tot+=f; if(pairs+miss==0) nTrue+=1
				if(moved){ if(f<low._1-1e-9){ extra; low=(f,s"false $pairs missing $miss leads $n varied $varied in $parts"); near=snap }; if(pairs+miss==0&&fits&&e<bestE-1e-9){ bestE=e; best=snap } } }
			done=mv; this }
		def text={ val sb=new StringBuilder; for(p<-0 until 3){ var i=0; while(i<n){ val v= !plain(i); if(v&&(i==0||plain(i-1))) sb.append("["); sb.append(five(if(p==2) w(i)%NM else if(p==1) w(i)/NM else z(i)/3).abbrev); if(v&&(i==n-1||plain(i+1))) sb.append("]"); sb.append(calls(z(i)%3)); if(z(i)%3>0) sb.append(" "); i+=1 }; sb.append("| ") }; sb.toString }
		def check()={ val a=(pairs,miss); val m=music; rebuild(); require(a==(pairs,miss)&&math.abs(m-music)<1e-6,s"counters $a against ${(pairs,miss)}") }
		def runCount=(0 until n).map(i=>ru(h(i)*NM+z(i)/3)+ru(a1(h(i))*NM+w(i)/NM)+ru(a2(h(i))*NM+w(i)%NM)).sum
		def sum1={ extra; f"length ${n*96} varied $varied in $parts calls ${3*ncall} music $music%.1f runs $runCount balance ${100*cnt.min/cnt.max} E $bestE%.2f true $nTrue" }
	}
}
