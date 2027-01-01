import T._
import java.util.SplittableRandom
import java.util.concurrent._

/** Starts the wider search from the main blocks of peals already found, from a lead giving part end 34256 or 42356, with the first two parts made the same */
object Warm { var free=false; import Vary.{Sol,rounds}
	/** starts of one peal: the leads of a part, with the turn of the part end and the methods of each part */
	def starts(tx:String):Seq[(Array[Int],Array[Int],Array[Array[Int]],Int)]={ val s=new Polish.St(tx,1,0,0,0,0,0); val hs=scala.collection.mutable.ArrayBuffer[Int](); val ms=scala.collection.mutable.ArrayBuffer[Array[Int]](); val cs=scala.collection.mutable.ArrayBuffer[Int]()
		for(i<-0 until s.n){ val b=s.bi.indexOf(i); hs+=s.mh(i); ms+=Array.fill(3)(s.mq(i)/3); cs+=(if(b>=0) 2 else s.mq(i)%3); if(b>=0){ var y=s.blockHead(b,0); for(j<-0 until 7){ hs+=y; ms+=Array.tabulate(3)(p=>s.bm(b)(p)(j)); cs+=(if(j==6) 2 else 0); y=next(y)(s.bm(b)(0)(j)*3) } } }
		val n=hs.length; val p1=s.pe(1); for(i<-0 until n) require(next(hs(i))(ms(i)(0)*3+cs(i))==(if(i+1<n) hs(i+1) else p1*7),s"lead $i")
		val home=lhIx((1 to 8).toList); val gs=(0 until 120).filter{g=>val q=mulP(mulP(g)(p1))(inv(g)); q==pe}; val g0=gs(0)
		(0 until n).filter(hs(_)%7==0).flatMap{ st=>val iv=inv(hs(st)/7); val q=mulP(mulP(iv)(p1))(hs(st)/7); val good=q==pe||q==mulP(pe)(pe); if(!good&& !free) None else { val ix=(0 until n).map(i=>(st+i)%n).toArray; val gg=if(good) iv else g0; val turn=if(good&&q!=pe) 2 else 1
			Some((ix.map{i=>val x=if(i>=st) hs(i) else mulP(p1)(hs(i)/7)*7+hs(i)%7; mulP(gg)(x/7)*7+x%7},ix.map(cs(_)),Array.tabulate(3)(p=>ix.map(i=>ms(i)(if(i>=st) p else (p+1)%3))),turn)) } } }
	def main(a:Array[String]):Unit={ val z=System.nanoTime; val g=a.map(_.split("=")).filter(_.length==2).map(x=>x(0)->x(1)).toMap; def dd(k:String,v:Double)=g.get(k).map(_.toDouble).getOrElse(v); def secs=(System.nanoTime-z)/1000000000
		val seed=dd("seed",1).toLong; free=dd("free",0)>0; val limit=dd("limit",45); val rnd=new SplittableRandom(seed*99); val near=dd("near",4); val lines=scala.io.Source.fromFile(g.getOrElse("file","known.txt")).getLines().map(_.trim).filter(_.nonEmpty).toArray
		val all=lines.indices.flatMap(i=>try starts(lines(i)).map(s=>(i,s)) catch { case e:Throwable=>println(s"$i $e"); Nil }).toArray; println(s"${lines.length} peals, ${all.map(_._1).distinct.length} with the part end, ${all.length} starts [${secs}s]"); System.out.flush()
		/** the closest states so far, at most four from any one peal */
		case class Near(f:Double,from:Int,turn:Int,sol:Sol,key:String); var pool=List[Near](); val keep=dd("pool",40).toInt; val met=scala.collection.mutable.HashSet[String](); val tally=new Array[Int](12); var got=0; var jobs=0; var fresh=0; var last=0L; val lo=dd("lo",53).toInt; val hi=dd("hi",54).toInt; val none=dd("mended",1)==0
		def run(st:Int,turn:Int,wM:Double,wC:Double,wB:Double)=new Vary.Run(rnd.nextLong(),turn,lo,hi,0.33,0.34,dd("wK",0.02),dd("wV",0.03),dd("wS",0.1),wM,wC,wB,st)
		def add(x:Near)=if(!pool.exists(_.key==x.key)){ val (same,other)=pool.partition(_.from==x.from); pool=(other++(x::same).sortBy(_.f).take(4)).sortBy(_.f).take(keep) }
		def show()={ println(f"[${secs}s] jobs $jobs fresh $fresh pool ${pool.take(10).map(p=>f"${p.from}:${p.f}%.2f").mkString(" ")} mending left ${tally.mkString(" ")} true $got"); System.out.flush() }
		while(secs<limit){ jobs+=1; val again=pool.length>=6&&rnd.nextInt(4)>0; val (i,turn,sol)=if(again){ val p=pool(math.min(rnd.nextInt(pool.length),rnd.nextInt(pool.length))); (p.from,p.turn,p.sol) } else { fresh+=1; val (i,(h,c,m,turn))=all(rnd.nextInt(all.length)); val x=rnd.nextInt(3); val y=(x+1+rnd.nextInt(2))%3; val n=h.length; def pad(v:Array[Int])=v++new Array[Int](Vary.M-n); (i,turn,new Sol(n,pad(h),pad(Array.tabulate(n)(j=>m(x)(j)*3+c(j))),pad(m(y).clone))) }
			val r=run(sol.h(0),turn,0,0,0); r.load(sol); r.anneal(dd("moves",1e5).toLong,if(again) dd("t2",0.2) else dd("t0",0.25),dd("t1",0.08),true)
			if(r.best!=null){ r.load(r.best); if(met.add(r.text)){ got+=1; println(s"TRUE from $i [${secs}s] ${r.sum1} start ${lh(r.start).mkString}"); println("  "+r.text); System.out.flush() } }
			else { r.load(r.near); val f0=r.low._1; add(Near(f0,i,turn,r.near,r.text)); if(f0<=near&& !none) for(_<-0 until dd("tries",2).toInt){ val f=new Finish.Fin(r.near,rnd.nextLong(),turn,0.03,0.03,0.05,sol.h(0)); f.mend(dd("mend",40000).toInt,dd("m0",0.2),dd("m1",0.06)); val u=f.pairs+f.miss; tally(math.min(u,11))+=1; if(u==0&&met.add(f.text)){ got+=1; f.extra; println(s"MENDED from $i [${secs}s] length ${f.leads*32} varied ${f.varied} in ${f.parts} changed ${f.dl} for ${f.dh.length}"); println("  "+f.text); System.out.flush() } } }
			if(secs-last>=60){ last=secs; show() } }
		show() }
}
