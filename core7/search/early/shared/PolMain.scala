import T._
import java.util.SplittableRandom
import Trio.{Sol,M}

/** Improves true peals of the new shape for music, changes of method and balance, keeping their part end, their shared London and Lessness, and at most one changed stretch in part 3 */
object PolMain { def tokens(s:String)="[A-Z][-']?".r.findAllIn(s.replaceAll("[\\[\\] {}]","")).toArray
	def meth(s:String)=names.indexOf(s.substring(0,1)); def call(s:String)=if(s.length==1) 0 else calls.indexOf(s.substring(1))
	def read(tx:String):(Sol,Int)={ val ps=tx.split("\\|").map(_.trim).filter(_.nonEmpty); val a=tokens(ps(0)); val b=tokens(ps(1)); val n=a.length; val cut=ps(2).indexOf('{'); val end=ps(2).indexOf('}'); val pre=if(cut<0) tokens(ps(2)) else tokens(ps(2).substring(0,cut)); val dev=if(cut<0) Array[String]() else tokens(ps(2).substring(cut,end)); val post=if(cut<0) Array[String]() else tokens(ps(2).substring(end)); val df=if(cut<0) 0 else pre.length; val dl=if(cut<0) 0 else n-pre.length-post.length
		val z=new Array[Int](M); val w=new Array[Int](M); def path(st:Int)={ val h=new Array[Int](M); var x=st; for(i<-0 until n){ h(i)=x; x=next(x)(z(i)) }; (h,x) }
		for(i<-0 until n){ z(i)=meth(a(i))*3+call(a(i)); val m3=if(i<pre.length) meth(pre(i)) else if(i>=df+dl&&cut>=0) meth(post(i-df-dl)) else meth(b(i)); w(i)=meth(b(i))*NM+m3 }
		/** renames the working bells so that the part end turns 2, 3 and 4 */
		val e=path(Trio.rounds)._2/7; val pp=mulP(pe)(pe); val g=if(e==pe||e==pp) 0 else (0 until 120).find(g=>mulP(mulP(g)(e))(inv(g))==pe).getOrElse(-1); if(g<0) return (new Sol(n,z,z,w),0); val h=path(if(e==pe||e==pp) Trio.rounds else g*7)._1; val turn=if(e==pp) 2 else 1
		val p1=if(turn==1) pe else pp; val p2=mulP(p1)(p1); var y=if(dl>0) mulP(p2)(h(df)/7)*7+h(df)%7 else 0; val dh=dev.map{d=>val q=y; y=next(y)(meth(d)*3+call(d)); q}; (new Sol(n,h,z,w,df,dl,dh,dev.map(d=>meth(d)*3+call(d))),turn) }
	def main(a:Array[String]):Unit={ val z=System.nanoTime; val g=a.map(_.split("=")).filter(_.length==2).map(x=>x(0)->x(1)).toMap; def dd(k:String,v:Double)=g.get(k).map(_.toDouble).getOrElse(v); def secs=(System.nanoTime-z)/1000000000; val rnd=new SplittableRandom(dd("seed",1).toLong*31)
		def make(s:Sol,turn:Int)=new Mend.Fin(s,rnd.nextLong(),turn,dd("wD",0.04),dd("wV",0.02),dd("wS",0.15),s.h(0),dd("wM",0.03),dd("wC",0.03),dd("wBal",0.05))
		case class One(f:Double,from:Int,turn:Int,sol:Sol,key:String); val in=g("files").split(",").flatMap(f=>scala.io.Source.fromFile(f).getLines()).filter(l=>l.startsWith("  ")&&l.count(_=='|')==3).map(_.trim).distinct
		var pool=in.zipWithIndex.toList.flatMap{case(t,i)=>val (s,turn)=read(t); if(turn==0) None else { val r=make(s,turn); if(r.pairs+r.miss>0){ println(s"not true: ${r.pairs} ${r.miss} $t"); None } else Some(One(r.energy,i,turn,s,r.text)) } }.sortBy(_.f); println(s"${in.length} read, ${pool.length} true, best ${pool.headOption.map(_.f)} [${secs}s]"); var jobs=0; var kept=0L
		while(secs<dd("limit",45)&&pool.nonEmpty){ jobs+=1; val p=pool(math.min(rnd.nextInt(pool.length),rnd.nextInt(pool.length))); val r=make(p.sol,p.turn); r.anneal(dd("moves",1e5).toLong,dd("t0",0.25)*(0.4+0.8*rnd.nextDouble()),0.06,false); kept+=r.nTrue; if(r.best!=null){ val e=r.bestE; r.load(r.best); r.check(); val tx=r.text; if(!pool.exists(_.key==tx)){ val (same,other)=pool.partition(_.from==p.from); pool=(other++(One(e,p.from,p.turn,r.best,tx)::same).sortBy(_.f).take(dd("same",8).toInt)).sortBy(_.f).take(40) } } }
		println(s"[${secs}s] jobs $jobs true moves $kept"); for(p<-pool.take(dd("top",4).toInt)){ val r=make(p.sol,p.turn); r.bestE=p.f; println(s"BEST from ${p.from} ${r.sum1}"); println("  "+p.key) } }
}
