import T._
import java.util.SplittableRandom
import Trio.{Sol,rounds,M}

/** Repairs known peals into the new shape and improves every true one met */
object TrioMain { def main(a:Array[String]):Unit={ val z=System.nanoTime; val g=a.map(_.split("=")).filter(_.length==2).map(x=>x(0)->x(1)).toMap; def dd(k:String,v:Double)=g.get(k).map(_.toDouble).getOrElse(v); def secs=(System.nanoTime-z)/1000000000
	val seed=dd("seed",1).toLong; val limit=dd("limit",45); Warm.free=dd("free",0)>0; val rnd=new SplittableRandom(seed*99); val lines=scala.io.Source.fromFile(g.getOrElse("file","known.txt")).getLines().map(_.trim).filter(_.nonEmpty).toArray
	val all=lines.indices.flatMap(i=>Warm.starts(lines(i)).map(s=>(i,s))).toArray; println(s"${all.map(_._1).distinct.length} peals, ${all.length} starts, clashes a lead ${Trio.nb.map(_.length).sum/R.NR} [${secs}s]"); System.out.flush()
	case class Near(f:Double,from:Int,turn:Int,sol:Sol,key:String); var pool=List[Near](); var good=List[Near](); var jobs=0; var got=0; var tuned=0; var sum=0.0; val lo=dd("lo",53).toInt; val hi=dd("hi",54).toInt
	def run(s:Sol,turn:Int,m:Double)=new Trio.Run(rnd.nextLong(),turn,lo,hi,0.33,0.34,0.02,dd("wV",0.03),dd("wS",0.15),m*dd("wM",0.02),m*dd("wC",0.03),m*dd("wBal",0.05),s.h(0))
	def add(l:List[Near],x:Near,most:Int)=if(l.exists(_.key==x.key)) l else { val (same,other)=l.partition(_.from==x.from); (other++(x::same).sortBy(_.f).take(most)).sortBy(_.f).take(40) }
	while(secs<limit){ jobs+=1; if(good.nonEmpty&&rnd.nextInt(100)<dd("tune",60)){ val p=good(math.min(rnd.nextInt(good.length),rnd.nextInt(good.length))); val r=run(p.sol,p.turn,1); r.load(p.sol); r.anneal(dd("tmoves",1e5).toLong,dd("t3",0.2)*(0.4+rnd.nextDouble()),0.06,false); tuned+=1; if(r.best!=null){ val e=r.bestE; r.load(r.best); r.check(); good=add(good,Near(e,p.from,p.turn,r.best,r.text),6) } }
		else { val again=pool.length>=6&&rnd.nextInt(3)>0; val (i,turn,sol)=if(again){ val p=pool(math.min(rnd.nextInt(pool.length),rnd.nextInt(pool.length))); (p.from,p.turn,p.sol) } else { val (i,(h,c,m,turn))=all(rnd.nextInt(all.length)); val x=rnd.nextInt(3); val y=(x+1+rnd.nextInt(2))%3; val n=h.length; def pad(v:Array[Int])=v++new Array[Int](M-n); val el=(k:Int)=>k>=5
				(i,turn,new Sol(n,pad(h),pad(Array.tabulate(n)(j=>(if(el(m(0)(j))) m(x)(j) else m(0)(j))*3+c(j))),pad(Array.tabulate(n)(j=>if(el(m(0)(j))) m(x)(j)*NM+m(y)(j) else m(1)(j)*NM+m(2)(j))))) }
			val r=run(sol,turn,0); r.load(sol); r.anneal(dd("moves",6e4).toLong,if(again) 0.18 else 0.22,0.07,true); sum+=r.low._1
			if(r.best!=null){ got+=1; val q=run(r.best,turn,1); q.load(r.best); require(q.pairs+q.miss==0); if(got<=dd("say",3)){ q.extra; println(s"TRUE from $i [${secs}s] ${q.sum1}"); println("  "+q.text); System.out.flush() }; good=add(good,Near(q.energy,i,turn,r.best,q.text),6) } else { r.load(r.near); pool=add(pool,Near(r.low._1,i,turn,r.near,r.text),4) } } }
	println(f"[${secs}s] jobs $jobs true $got tuned $tuned nearest ${sum/(jobs-tuned).max(1)}%.1f pool ${pool.take(8).map(p=>f"${p.from}:${p.f}%.2f").mkString(" ")} good ${good.take(8).map(p=>f"${p.from}:${p.f}%.2f").mkString(" ")}")
	for(p<-pool.take(dd("near",0).toInt)){ val r=run(p.sol,p.turn,0); r.load(p.sol); r.extra; println(s"NEAR from ${p.from} false ${r.pairs} missing ${r.miss} (${(0 until 343).filter(u=>r.A(u)==0).map(u=>names(u/49)+" bell "+(u/7%7+2)+" in "+(u%7+2)).mkString(", ")}) ${r.sum1}"); println("  "+p.key) }
	for(p<-good.groupBy(_.from).toSeq.map(_._2.minBy(_.f)).sortBy(_.f).take(dd("top",4).toInt)){ val r=run(p.sol,p.turn,1); r.load(p.sol); r.bestE=p.f; println(s"BEST from ${p.from} ${r.sum1}"); println("  "+p.key) } }
}
