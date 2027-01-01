import T._
import java.util.SplittableRandom
import java.util.concurrent._

/** Varied courses rung with the same methods in two parts and different ones in the third, each listed exactly with the leads it rules out */
object V {
	val WD=(NL+63)/64; val hs=Array.tabulate(120)(c=>Iterator.iterate(c*7)(plain2(_)).take(7).toArray)
	val setOf=Array.fill(120)(-1); val sets:Array[Array[Int]]={ val b=scala.collection.mutable.ArrayBuffer[Array[Int]](); for(c<-0 until 120 if setOf(c)<0){ val t=Array(c,mulP(pe)(c),mulP(pe)(mulP(pe)(c))); t.foreach(x=>setOf(x)=b.size); b+=t }; b.toArray }
	def digits(k:Int,high:Boolean)=Array.tabulate(8)(i=>((k>>>(3*(if(high) 7-i else i)))&7)+1)
	val high=digits(rows(lhIx((1 to 8).toList),"B")(0),true).toList==(1 to 8).toList
	def run(a:Int,b:Int,c:Int,d:Int)=(b-a==1&&c-b==1&&d-c==1)||(a-b==1&&b-c==1&&c-d==1)
	/** music of a lead: runs of four at either end, with 5678 and 8765 counting double and 6578 a half */
	val lm=Array.tabulate(N*NM)(l=>rows(l/NM,five(l%NM).abbrev).map{k=>val r=digits(k,high); def e(i:Int)=if(run(r(i),r(i+1),r(i+2),r(i+3))) (if(r(i)+r(i+3)==13&&math.min(r(i),r(i+3))==5) 2.0 else 1.0) else 0.0; e(0)+e(4)+(if(r(4)==6&&r(5)==5&&r(6)==7&&r(7)==8) 0.5 else 0.0)}.sum)
	val runs=Array.tabulate(N*NM)(l=>rows(l/NM,five(l%NM).abbrev).map{k=>val r=digits(k,high); (if(run(r(0),r(1),r(2),r(3))) 1 else 0)+(if(run(r(4),r(5),r(6),r(7))) 1 else 0)}.sum)
	val om=Array.tabulate(NL)(l=>(0 until 3).map(j=>lm(lhOf(l/NM)(j)*NM+l%NM)).sum); val oruns=Array.tabulate(NL)(l=>(0 until 3).map(j=>runs(lhOf(l/NM)(j)*NM+l%NM)).sum)
	class Item(val set:Int,val slot:Int,val ls:Array[Int],val keys:Set[Int]){ val music=ls.map(lm(_)).sum; val rn=ls.map(runs(_)).sum; val cnt=(0 until NM).map(m=>ls.count(_%NM==m)).toArray; val at=ls.map(l=>l/NM->l%NM).toMap }
	val slots=Cfg.blocks.split(",").map(_.map(c=>names.indexOf(c)).toArray)
	/** each arrangement has v in two parts and the opposite methods in part j */
	val items:Array[Item]=(for((g,e)<-slots.zipWithIndex;s<-0 until 40;j<-0 until 3;v<-0 until 128) yield { val ls=(for(p<-0 until 3;i<-0 until 7) yield hs(sets(s)(p))(i)*NM+g(((if(p==j) 127^v else v)>>i)&1)).toArray
		val w=(for(l<-ls;q<-1 until 8) yield (l%NM,lh(l/NM)(q),q)).toSet.size; if(w<98) None else { val r=ls.map(l=>rows(l/NM,five(l%NM).abbrev).toSet); val u=r.reduce(_++_); if(u.size<r.map(_.size).sum) None else Some(new Item(s,e,ls,u)) } }).flatten.toArray
	val NI=items.length; val from=slots.indices.map(e=>items.indices.filter(items(_).slot==e).toArray).toArray
	val ban={ val by=new Array[List[Int]](1<<24); for(l<-0 until NL;k<-leadKeys(l)) by(k)=l::(if(by(k)==null) Nil else by(k)); items.map{ it=>val w=new Array[Long](WD); for(k<-it.keys if by(k)!=null;l<-by(k)) w(l>>6)|=1L<<(l&63); w } }
	def has(x:Int,l:Int)=((ban(x)(l>>6)>>>(l&63))&1).toInt
	val clash=Array.tabulate(NI,NI)((a,b)=>if(items(a).slot==items(b).slot) 0 else if(items(a).keys.exists(items(b).keys)) 1 else 0)
	val trues=(for(x<-from(0);y<-from(1) if clash(x)(y)==0) yield Array(x,y)).toArray
	val link=Array.tabulate(40)(c=>{ val a=new Array[Boolean](280); for(h<-0 until N){ val w=swap34(h); if(w>=0&&setOf(w/7)==c) a(orb(h))=true }; a })
}

/** Anneals the exact three part main block, starting from a lead with 5678 at home so that the part end is 34256 or 42356, together with the varied courses */
object TwoSame { import V._
	val K=10; import Core7Blocks.ways; val home=orb(lhIx((1 to 8).toList)); val need=five.indices.map(m=> !slots.exists(_.contains(m))).toArray
	val work=Array.tabulate(NL)(l=>(if(need(l%NM)) atw(l) else Array[Int]())++(if(l/NM==home) Array(NA) else Array[Int]())); val NE=(0 to NA).count(a=>a==NA||need(a/35))
	class Sol(val n:Int,val o:Array[Int],val q:Array[Int],val d:Array[Int],val xs:Array[Int])
	class Run(seed:Long,lo:Int,hi:Int,wB:Double,wX:Double,wK:Double,wM:Double,wC:Double,wBal:Double){ val rnd=new SplittableRandom(seed); val M=64; val E2=slots.length; val wL=2.0
		var n=0; var o=new Array[Int](M); var q=new Array[Int](M); var d=new Array[Int](M); var xs=trues(rnd.nextInt(trues.length)).clone; val ie=new Array[Double](NI); val pe2=new Array[Double](trues.length); val G=new Array[Int](NL); val F=new Array[Int](NL); val A=new Array[Int](NA+1); var pairs=0; var miss=NE; var bans=0; var xx=0; var links=0; var music=0.0; var ncall=0
		def lead(i:Int)=o(i)*NM+q(i)/3
		def on(l:Int)={ pairs+=F(l); val v=nbr(l); var i=0; while(i<v.length){ F(v(i))+=1; i+=1 }; bans+=G(l); val w=work(l); i=0; while(i<w.length){ if(A(w(i))==0) miss-=1; A(w(i))+=1; i+=1 }; music+=om(l) }
		def off(l:Int)={ val v=nbr(l); var i=0; while(i<v.length){ F(v(i))-=1; i+=1 }; pairs-=F(l); bans-=G(l); val w=work(l); i=0; while(i<w.length){ A(w(i))-=1; if(A(w(i))==0) miss+=1; i+=1 }; music-=om(l) }
		def lk(z:Int)=z%3==0&&seconds(z/3)
		def unlinked={ var u=0; var e=0; while(e<E2){ val a=link(items(xs(e)).set); var i=0; var ok=false; while(!ok&&i<n){ if(lk(q(i))&&a(o(if(i+1==n) 0 else i+1))) ok=true; i+=1 }; if(!ok) u+=1; e+=1 }; u }
		def rebuild()={ java.util.Arrays.fill(F,0); java.util.Arrays.fill(A,0); java.util.Arrays.fill(G,0); for(l<-0 until NL;x<-xs) G(l)+=has(x,l); pairs=0; bans=0; miss=NE; music=xs.map(items(_).music).sum; ncall=0; for(i<-0 until n){ on(lead(i)); if(q(i)%3>0) ncall+=1 }; xx=(for(a<-0 until E2;b<-0 until a) yield clash(xs(a))(xs(b))).sum; links=unlinked }
		def lenPen(k:Int)=if(k<lo) (lo-k)*1.5 else if(k>hi) (k-hi)*1.5 else 0.0
		val cnt=new Array[Int](NM)
		/** cost of ringing a method for two or more leads together, for over four leads together, and of an uneven share of the methods */
		def shape={ java.util.Arrays.fill(cnt,0); var s=0.0; var r=1; var i=0; while(i<n){ cnt(q(i)/3)+=3; if(i>0){ if(q(i)/3==q(i-1)/3){ s+=wC; r+=1; if(r>4) s+=wC*3 } else r=1 }; i+=1 }; var e=0; while(e<E2){ val c=items(xs(e)).cnt; i=0; while(i<NM){ cnt(i)+=c(i); i+=1 }; e+=1 }; var a=0; var b=1000; i=0; while(i<NM){ if(cnt(i)>a) a=cnt(i); if(cnt(i)<b) b=cnt(i); i+=1 }; s+wBal*math.max(0.0,0.7*a-b) }
		def hard=pairs+wB*bans+wX*xx+miss
		def extra=lenPen(n)+wL*links+(if(wC+wBal>0) shape else 0.0)
		def energy=hard+extra+wK*ncall-wM*music
		def snap=new Sol(n,o.clone,q.clone,d.clone,xs.clone)
		def load(c:Sol)={ n=c.n; o=c.o.clone; q=c.q.clone; d=c.d.clone; xs=c.xs.clone; rebuild() }
		def random(len:Int)={ n=len; var ok=false; while(!ok){ var x=rnd.nextInt(N); val y=lhOf(orb(x))((ph(x)+1+rnd.nextInt(2))%3); var i=0; ok=true
			while(i<n&&ok){ val left=n-i; val c=(0 until NM*3).filter(z=>next(x)(z)>=0&&(left>K||ways(left-1,next(x)(z),y)>0)); if(c.isEmpty) ok=false else { val z=c(rnd.nextInt(c.length)); o(i)=orb(x); q(i)=z; val w=next(x)(z); d(i)=(ph(w)-ph(x)+3)%3; x=w; i+=1 } }; if(ok&&x!=y) ok=false }; rebuild() }
		val wt=new Array[Double](NM*3); val gd=new Array[Double](NM*3); val eF=new Array[Double](300); val eB=new Array[Double](8); val eA=new Array[Double](10); val eC=new Array[Double](3); val eM=new Array[Double](NL)
		def weigh(x:Int,left:Int,yy:Int)={ var sum=0.0; var m=0; val ob=orb(x)*NM; val nx=next(x); while(m<NM){ val l=ob+m; val v=work(l); var c=0; var g=0; while(g<v.length){ if(A(v(g))==0) c+=1; g+=1 }
			val tm=eF(F(l))*eB(G(l))*eA(c)*eM(l); var c1=0; while(c1<3){ val z=m*3+c1; val w=nx(z); val g1=if(w<0) 0.0 else ways(left-1,w,yy); val u=if(g1>0) tm*eC(c1)*g1 else 0.0; wt(z)=u; gd(z)=g1; sum+=u; c1+=1 }; m+=1 }; sum }
		var best:Sol=null; var bestE=1e9; var truth=List[(Double,Sol)](); var nTrue=0L; var low=(1e9,""); val sum=new Array[Double](2)
		def seen(e:Double)={ if(e<bestE-1e-9&&pairs+bans+miss+xx+links==0&&n>=lo&&n<=hi){ bestE=e; best=snap } }
		def anneal(moves:Long,t0:Double,t1:Double)={ var e=energy; var mv=0L; var t=t0; val no=new Array[Int](K+3); val nq=new Array[Int](K+3); val nd=new Array[Int](K+3); val rl=new Array[Int](K+3)
			while(mv<moves){ if((mv&1023)==0){ t=t0*math.pow(t1/t0,mv.toDouble/moves); for(x<-eF.indices) eF(x)=math.exp(-x/t); for(x<-eB.indices) eB(x)=math.exp(-wB*x/t); for(x<-eA.indices) eA(x)=math.exp(x/t); eC(0)=1; eC(1)=math.exp(-wK/t)*0.5; eC(2)=math.exp(-wK/t)*0.3; for(l<-0 until NL) eM(l)=math.exp(wM*om(l)/t) }; mv+=1
				if(rnd.nextInt(150)==0){ val on2=(0 until n).filter(a=>lk(q(a))).map(a=>o((a+1)%n)).toArray; val ls=Array.tabulate(n)(lead); val lkd=Array.tabulate(40)(s=>on2.exists(link(s)(_)))
						var x=0; while(x<NI){ val w=ban(x); var v=0; var a=0; while(a<n){ v+=((w(ls(a)>>6)>>>(ls(a)&63))&1).toInt; a+=1 }; ie(x)=wB*v+(if(lkd(items(x).set)) 0 else wL)-wM*items(x).music; x+=1 }
						val o0=xs; var lw=1e9; var g=0; while(g<trues.length){ val p=trues(g); pe2(g)=ie(p(0))+ie(p(1)); if(wC+wBal>0){ xs=p; pe2(g)+=shape }; if(pe2(g)<lw) lw=pe2(g); g+=1 }; xs=o0
						var s=0.0; g=0; while(g<trues.length){ s+=math.exp((lw-pe2(g))/t); g+=1 }; var r=rnd.nextDouble()*s; g= -1; while(r>=0&&g<trues.length-1){ g+=1; r-=math.exp((lw-pe2(g))/t) }; val nw=trues(g)
						if(nw(0)!=o0(0)||nw(1)!=o0(1)){ xs=nw.clone; var c=0; while(c<2){ music+=items(nw(c)).music-items(o0(c)).music; var l=0; while(l<NL){ G(l)+=has(nw(c),l)-has(o0(c),l); l+=1 }; c+=1 }; bans=0; var l=0; while(l<n){ bans+=G(ls(l)); l+=1 }; links=unlinked; e=energy; seen(e) } }
				else { val i=rnd.nextInt(n); val k=1+rnd.nextInt(K); val k2=k+(rnd.nextInt(8) match { case 0=> -1; case 1=>1; case 2=> -2; case 3=>2; case _=>0 })
					if(k2>=1&&k2<=K&&k<n&&n-k+k2<=M-2){ var sh=0; var j=0; while(j<k){ sh+=d((i+j)%n); j+=1 }; var tot=0; j=0; while(j<n){ tot+=d(j); j+=1 }; val turn=if(rnd.nextInt(4)==0) 1+rnd.nextInt(2) else 0
						val x0=lhOf(o(i))(0); val end=o((i+k)%n); val y=lhOf(end)((sh+turn)%3); val y0=lhOf(end)(sh%3)
						if((tot+turn)%3!=0&&ways(k2,x0,y)>0){ val ex0=extra; val o0=o; val q0=q; val d0=d; val n0=n; val l0=links; val c0=ncall
							j=0; while(j<k){ rl(j)=lead((i+j)%n); if(q((i+j)%n)%3>0) ncall-=1; off(rl(j)); j+=1 }
							var lr=0.0; var x=x0; j=0; while(j<k){ val z=q((i+j)%n); lr-=math.log(weigh(x,k-j,y0)/gd(z)); on(rl(j)); x=next(x)(z); j+=1 }; j=0; while(j<k){ off(rl(j)); j+=1 }
							x=x0; j=0; while(j<k2){ val s=weigh(x,k2-j,y); var u=rnd.nextDouble()*s; var z= -1; var h=0; while(h<NM*3&&u>=0){ if(wt(h)>0){ z=h; u-=wt(h) }; h+=1 }; lr+=math.log(s/gd(z)); no(j)=orb(x); nq(j)=z; val w=next(x)(z); nd(j)=(ph(w)-ph(x)+3)%3; on(no(j)*NM+z/3); if(z%3>0) ncall+=1; x=w; j+=1 }
							val oo=new Array[Int](M); val qq=new Array[Int](M); val dd=new Array[Int](M); j=0; while(j<k2){ oo(j)=no(j); qq(j)=nq(j); dd(j)=nd(j); j+=1 }; j=k; while(j<n){ val a=(i+j)%n; oo(j-k+k2)=o(a); qq(j-k+k2)=q(a); dd(j-k+k2)=d(a); j+=1 }
							o=oo; q=qq; d=dd; n=n-k+k2; links=unlinked
							if(math.log(rnd.nextDouble())<lr+(ex0-extra)/t){ e=energy; seen(e) } else { j=0; while(j<k2){ off(oo(j)*NM+qq(j)/3); j+=1 }; o=o0; q=q0; d=d0; n=n0; links=l0; ncall=c0; j=0; while(j<k){ on(rl(j)); j+=1 } } } } }
				val f=pairs+bans+miss+xx+links; sum(0)+=f; if(f==0) nTrue+=1; if(f<low._1) low=(f,s"$pairs+$bans+$xx missing $miss unlinked $links leads $n") }
			this }
		/** the whole peal from the lead with 5678 at home, starting where neither the varied courses nor the start is split */
		def text={ val s=(0 until n).find(i=>o(i)==home).get; val sb=new StringBuilder; var p=ph(lhIx((1 to 8).toList))
			for(part<-0 until 3){ val left=scala.collection.mutable.Set(xs.indices:_*); for(j<-0 until n){ val i=(s+j)%n; val h=lhOf(o(i))(p); val z=q(i); sb.append(five(z/3).abbrev); val nx=next(h)(z); require(orb(nx)==o((i+1)%n)); p=ph(nx)
				val sw=if(lk(z)) swap34(nx) else -1; left.find(e=>sw>=0&&setOf(sw/7)==items(xs(e)).set) match { case Some(e)=>{ val it=items(xs(e)); sb.append("' ["); var y=sw; for(_<-0 until 7){ val m=it.at(y); sb.append(five(m).abbrev); y=next(y)(m*3) }; require(y==sw); sb.append("]' "); left-=e }; case None=>{ sb.append(calls(z%3)); if(z%3>0) sb.append(" ") } } }; sb.append("| "); require(left.isEmpty) }
			sb.toString }
	}
	def main(a:Array[String]):Unit={ val z=System.nanoTime; val g=a.map(_.split("=")).filter(_.length==2).map(x=>x(0)->x(1)).toMap; def dd(k:String,v:Double)=g.get(k).map(_.toDouble).getOrElse(v); def secs=(System.nanoTime-z)/1000000000
		println(s"blocks ${Cfg.blocks}: ${from.map(_.length).mkString(" and ")} courses, true pairs ${(for(x<-from(0);y<-from.last if clash(x)(y)==0) yield 1).size}, leads ruled out ${from.map(f=>f.map(x=>ban(x).map(java.lang.Long.bitCount(_)).sum).sum/f.length).mkString(" and ")} of $NL [${secs}s]"); System.out.flush()
		val moves=dd("moves",3e6).toLong; val ex=Executors.newFixedThreadPool(dd("threads",1).toInt); val seed=dd("seed",1).toLong
		val fs=(0 until dd("jobs",3).toInt).map(i=>ex.submit(new Callable[Unit]{ def call()=try { val r=new Run(seed+i,dd("lo",39).toInt,dd("hi",41).toInt,dd("wB",0.5),dd("wX",0.5),dd("wK",0.02),dd("wM",0),dd("wC",0),dd("wBal",0)); r.random(40); val s0=System.nanoTime; r.anneal(moves,dd("t0",1),dd("t1",0.25)); val sp=moves*1000000/((System.nanoTime-s0)/1000)
			TwoSame.synchronized{ println(f"seed ${seed+i} mean ${r.sum(0)/moves}%.2f nearest ${r.low._2} true moves ${r.nTrue} ${sp}/s [${secs}s]"); if(r.best!=null){ r.load(r.best); println(f"TRUE length ${(r.n+7*r.E2)*96} music ${r.music}%.1f runs ${(0 until r.n).map(j=>oruns(r.lead(j))).sum+r.xs.map(items(_).rn).sum} E ${r.bestE}%.2f"); println("  "+r.text) }; System.out.flush() } } catch { case t:Throwable=>t.printStackTrace() } }))
		fs.foreach(_.get); ex.shutdown() }
}
