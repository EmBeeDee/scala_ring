import T._
import java.util.SplittableRandom
import java.util.concurrent._

/** Lets one stretch of leads in one part differ from the other two, and chooses the methods of the varied blocks, so that the whole peal is true and has all the work */
object Deviate {
	val NW=Repair.NW; val K=8
	val W:Array[Array[Array[Double]]]={ val w=Array.fill(K+1,7,N)(0.0); for(a<-0 until 7) w(0)(a)(a)=1; for(k<-1 to K;a<-0 until 7;q<-0 until NM*3){ val x=next(a)(q); if(x>=0){ val b=inv(x/7); for(r<-0 until N){ val v=w(k-1)(x%7)(mulP(b)(r/7)*7+r%7); if(v>0) w(k)(a)(r)+=v } } }; w }
	/** number of paths of k leads between two lead heads */
	def ways(k:Int,x:Int,y:Int)=W(k)(x%7)(mulP(inv(x/7))(y/7)*7+y%7)
	class Run(txt:String,seed:Long,wD:Double){ val rnd=new SplittableRandom(seed); val base=Repair.parse(txt); val n=base.length; val h=base.map(_._1); val q=base.map(_._2); val in=base.map(_._3); val free=(0 until n).filter(in(_)).toArray
		val alts=free.map(i=>if(q(i)/3>=5) Array(5,6) else Array(1,3,4)); val F=new Array[Int](NW); val A=new Array[Int](343); var pairs=0; var miss=343
		def on(l:Int)={ pairs+=F(l); val v=Repair.nbr(l); var i=0; while(i<v.length){ F(v(i))+=1; i+=1 }; val u=Repair.work(l); i=0; while(i<7){ if(A(u(i))==0) miss-=1; A(u(i))+=1; i+=1 } }
		def off(l:Int)={ val v=Repair.nbr(l); var i=0; while(i<v.length){ F(v(i))-=1; i+=1 }; pairs-=F(l); val u=Repair.work(l); i=0; while(i<7){ A(u(i))-=1; if(A(u(i))==0) miss+=1; i+=1 } }
		def lead(i:Int)=h(i)*NM+q(i)/3; for(i<-0 until n) on(lead(i)); val before=(pairs,miss)
		/** the changed stretch: leads from..from+len-1 are replaced by path, a list of lead heads and method*3+call */
		case class Dev(from:Int,len:Int,ph:Array[Int],pq:Array[Int]){ def size=math.max(len,ph.length) }
		var dev=Dev(0,0,Array(),Array()); var best=1e9; var bestDev=dev; var bestQ=q.clone
		def energy=pairs+miss+wD*dev.size
		def take(d:Dev)={ var i=0; while(i<d.len){ off(lead(d.from+i)); i+=1 }; i=0; while(i<d.ph.length){ on(d.ph(i)*NM+d.pq(i)/3); i+=1 } }
		def drop(d:Dev)={ var i=0; while(i<d.ph.length){ off(d.ph(i)*NM+d.pq(i)/3); i+=1 }; i=0; while(i<d.len){ on(lead(d.from+i)); i+=1 } }
		val wt=new Array[Double](NM*3)
		def propose(t:Double):Dev={ if(rnd.nextInt(40)==0) return Dev(0,0,Array(),Array()); val near=dev.len>0&&rnd.nextInt(3)>0; val from=if(near) dev.from+rnd.nextInt(3)-1 else rnd.nextInt(n); val len=if(near) dev.len+rnd.nextInt(3)-1 else 1+rnd.nextInt(K); if(from<0||len<1||len>K||from+len>n) return null; var i=0; while(i<len){ if(in(from+i)) return null; i+=1 }
			val m=len+(rnd.nextInt(6) match { case 0=> -1; case 1=>1; case _=>0 }); if(m<1||m>K) return null; val y=if(from+len<n) h(from+len) else h(0); if(ways(m,h(from),y)==0) return null
			i=0; while(i<len){ off(lead(from+i)); i+=1 }; var x=h(from); val a=new Array[Int](m); val b=new Array[Int](m); var j=0
			while(j<m){ var s=0.0; var z=0; while(z<NM*3){ val v=next(x)(z); val g=if(v<0) 0.0 else ways(m-j-1,v,y); wt(z)=if(g>0){ val u=Repair.work(x*NM+z/3); var c=0; var e=0; while(e<7){ if(A(u(e))==0) c+=1; e+=1 }; g*math.exp((c-F(x*NM+z/3))/(t+0.15)) } else 0.0; s+=wt(z); z+=1 }
				var r=rnd.nextDouble()*s; var c= -1; z=0; while(z<NM*3&&r>=0){ if(wt(z)>0){ c=z; r-=wt(z) }; z+=1 }; a(j)=x; b(j)=c; on(x*NM+c/3); x=next(x)(c); j+=1 }
			j=0; while(j<m){ off(a(j)*NM+b(j)/3); j+=1 }; i=0; while(i<len){ on(lead(from+i)); i+=1 }; Dev(from,len,a,b) }
		def anneal(moves:Long,t0:Double,t1:Double)={ var mv=0L; var e=energy; while(mv<moves){ val t=t0*math.pow(t1/t0,mv.toDouble/moves); mv+=1
				if(rnd.nextInt(3)==0){ val o=dev; drop(o); val d=propose(t); if(d==null) take(o) else { dev=d; take(d); val ne=energy; if(ne<=e||rnd.nextDouble()<math.exp((e-ne)/t)) e=ne else { drop(d); dev=o; take(o) } } }
				else { val c=1+rnd.nextInt(3); val is=Array.fill(c)(rnd.nextInt(free.length)).distinct; val old=is.map(a=>q(free(a))); for(a<-is) off(lead(free(a))); for(a<-is){ val i=free(a); q(i)=alts(a)(rnd.nextInt(alts(a).length))*3+q(i)%3; on(lead(i)) }; val ne=energy; if(ne<=e||rnd.nextDouble()<math.exp((e-ne)/t)) e=ne else { for(a<-is) off(lead(free(a))); for((a,z)<-is.zip(old)){ q(free(a))=z; on(lead(free(a))) } } }
				if(e<best-1e-9){ best=e; bestDev=dev; bestQ=q.clone } }
			drop(dev); for(i<-free) off(lead(i)); System.arraycopy(bestQ,0,q,0,n); for(i<-free) on(lead(i)); dev=bestDev; take(dev); this }
		def text={ val sb=new StringBuilder; def put(z:Int)={ sb.append(five(z/3).abbrev) }; var i=0; while(i<n){ if(dev.len>0&&i==dev.from){ sb.append("{"); for(z<-dev.pq){ put(z); sb.append(calls(z%3)); if(z%3>0) sb.append(" ") }; sb.append("} "); i+=dev.len } else { if(in(i)&& !in(i-1)) sb.append("["); put(q(i)); if(in(i)&& !(i+1<n&&in(i+1))) sb.append("]"); sb.append(calls(q(i)%3)); if(q(i)%3>0) sb.append(" "); i+=1 } }; sb.toString }
		def length=(n-dev.len+dev.ph.length)*32
	}
	def main(a:Array[String]):Unit={ val z=System.nanoTime; val g=a.map(_.split("=")).filter(_.length==2).map(x=>x(0)->x(1)).toMap; def d(k:String,v:Double)=g.get(k).map(_.toDouble).getOrElse(v)
		val comps=g("files").split(",").flatMap(f=>scala.io.Source.fromFile(f).getLines()).filter(l=>l.startsWith("  ")&&l.contains("[")).map(_.trim).distinct; val ex=Executors.newFixedThreadPool(d("threads",1).toInt)
		val fs=for((c,i)<-comps.zipWithIndex;j<-0 until d("reps",2).toInt) yield ex.submit(new Callable[Unit]{ def call()=try { val r=new Run(c,d("seed",1).toLong+100*i+j,d("wD",0.03)); r.anneal(d("moves",4e5).toLong,d("t0",0.6),d("t1",0.1)); Deviate.synchronized{ println(f"comp $i rep $j false/missing ${r.before._1}/${r.before._2} -> ${r.pairs}/${r.miss} deviation ${r.dev.len} leads for ${r.dev.ph.length} length ${r.length}${if(r.pairs+r.miss==0) " TRUE ATW" else ""} [${(System.nanoTime-z)/1000000000}s]"); if(r.pairs+r.miss<=d("show",0)) println("  "+r.text); System.out.flush() } } catch { case t:Throwable=>t.printStackTrace() } })
		fs.foreach(_.get); ex.shutdown() }
}
