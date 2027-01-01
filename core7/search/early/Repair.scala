import T._
import java.util.SplittableRandom

/** Chooses the methods of the varied blocks, with every other lead left alone, so that the whole peal is true and has all the work */
object Repair {
	val NW=N*NM
	val nbr:Array[Array[Int]]={ val by=new Array[List[Int]](1<<24); val ks=Array.tabulate(NW)(l=>rows(l/NM,five(l%NM).abbrev)); for(l<-0 until NW;k<-ks(l)) by(k)=l::(if(by(k)==null) Nil else by(k)); ks.map(_.flatMap(by(_)).distinct) }
	val work:Array[Array[Int]]=Array.tabulate(NW)(l=>(1 until 8).map(p=>(l%NM)*49+(lh(l/NM)(p)-2)*7+p-1).toArray)
	/** lead heads, method*3+call and whether in a block, of a composition written out in full with its blocks in brackets */
	def parse(t:String):Array[(Int,Int,Boolean)]={ val s=t.replaceAll("[ |]",""); var h=lhIx((1 to 8).toList); val b=scala.collection.mutable.ArrayBuffer[(Int,Int,Boolean)](); var i=0; var in=false; while(i<s.length){ if(s(i)=='['){ in=true; i+=1 } else if(s(i)==']') { in=false; i+=1 } else { val m=names.indexOf(s(i)); var j=i+1; val closes=j<s.length&&s(j)==']'; if(closes) j+=1; val c=if(j<s.length&&s(j)=='-') 1 else if(j<s.length&&s(j)=='\'') 2 else 0; b+=((h,m*3+c,in)); h=next(h)(m*3+c); require(h>=0,s"tenors part at lead ${b.size}"); if(closes) in=false; i=if(c>0) j+1 else j } }; require(h==lhIx((1 to 8).toList),"does not come round"); b.toArray }
	class Run(txt:String,seed:Long,wF:Double,wA:Double){ val rnd=new SplittableRandom(seed); val base=parse(txt); val n=base.length; val h=base.map(_._1); val q=base.map(_._2); val free=(0 until n).filter(base(_)._3).toArray; val F=new Array[Int](NW); val A=new Array[Int](343); var pairs=0; var miss=343
		def on(l:Int)={ pairs+=F(l); val v=nbr(l); var i=0; while(i<v.length){ F(v(i))+=1; i+=1 }; for(a<-work(l)){ if(A(a)==0) miss-=1; A(a)+=1 } }
		def off(l:Int)={ val v=nbr(l); var i=0; while(i<v.length){ F(v(i))-=1; i+=1 }; pairs-=F(l); for(a<-work(l)){ A(a)-=1; if(A(a)==0) miss+=1 } }
		def lead(i:Int)=h(i)*NM+q(i)/3; for(i<-0 until n) on(lead(i))
		val alts=free.map(i=>if(q(i)/3>=5) Array(5,6) else Array(1,3,4))
		def anneal(moves:Long,t0:Double,t1:Double)={ var best=wF*pairs+wA*miss; var bq=q.clone; var mv=0L; while(mv<moves&&best>0&&free.nonEmpty){ val t=t0*math.pow(t1/t0,mv.toDouble/moves); mv+=1; val e=wF*pairs+wA*miss; val c=1+rnd.nextInt(3); val is=Array.fill(c)(rnd.nextInt(free.length)).distinct; val old=is.map(a=>q(free(a))); for(a<-is) off(lead(free(a))); for(a<-is){ val i=free(a); q(i)=alts(a)(rnd.nextInt(alts(a).length))*3+q(i)%3; on(lead(i)) }
				val ne=wF*pairs+wA*miss; if(ne<=e||rnd.nextDouble()<math.exp((e-ne)/t)){ if(ne<best){ best=ne; bq=q.clone } } else { for(a<-is) off(lead(free(a))); for((a,z)<-is.zip(old)){ q(free(a))=z; on(lead(free(a))) } } }
			for(i<-0 until n) off(lead(i)); System.arraycopy(bq,0,q,0,n); for(i<-0 until n) on(lead(i)); this }
		def text={ val sb=new StringBuilder; for(i<-0 until n){ if(base(i)._3&& !base(i-1)._3) sb.append("["); sb.append(five(q(i)/3).abbrev); if(base(i)._3&& !(i+1<n&&base(i+1)._3)) sb.append("]"); sb.append(calls(q(i)%3)); if(q(i)%3>0) sb.append(" ") }; sb.toString }
	}
}
