import T._
import java.util.SplittableRandom
import Trio.{Sol,M}

/** Looks for true peals whose first two parts are identical, or with wT differ in C/S/Y leads at that cost each, and whose third part has other methods with the same lead ends and at most one changed stretch, starting from peals whose parts all differ */
object TieMain { def main(a:Array[String]):Unit={ val z=System.nanoTime; val g=a.map(_.split("=")).filter(_.length==2).map(x=>x(0)->x(1)).toMap; def dd(k:String,v:Double)=g.get(k).map(_.toDouble).getOrElse(v); Trio.wT=dd("wT",0); Trio.free=Trio.wT>0; def secs=(System.nanoTime-z)/1000000000; val rnd=new SplittableRandom(dd("seed",1).toLong*97); Mend.grow=dd("grow",0).toInt
		case class One(f:Double,from:Int,turn:Int,sol:Sol,key:String)
		val in=g("files").split(",").flatMap(f=>scala.io.Source.fromFile(f).getLines()).filter(l=>l.count(_=='|')==3).map(_.trim).distinct.map(PolMain.read).filter(_._2>0); println(s"${in.length} starts [${secs}s]")
		/** with other=1, the lead head each block passes through which gives part ends 34256 and 42356 */
		val refs=in.map{case(s,turn)=>if(dd("other",0)==0) -1 else { val pp=mulP(pe)(pe); val p1=if(turn==1) pe else pp; (1 until s.n).map(s.h(_)).find(x=>x%7==0&& { val q=mulP(inv(x/7))(mulP(p1)(x/7)); q==pe||q==pp }).getOrElse(-1) } }; println(s"other starts ${refs.count(_>=0)}")
		def make(s:Sol,turn:Int,tune:Boolean,from:Int)={ Trio.ref=refs(from); new Mend.Fin(s,rnd.nextLong(),turn,dd("wD",0.01),0.0,0.0,s.h(0),if(tune) dd("wM",0.05) else 0.002,if(tune) dd("wC",0.03) else 0.004,if(tune) dd("wBal",0.08) else 0.004) }
		def tied(s:Sol):Sol={ val z=s.z.clone; val w=s.w.clone; for(i<-0 until s.n){ val m1=z(i)/3; val m2=w(i)/NM; val m3=w(i)%NM; val m=rnd.nextInt(3) match { case 0=>m1; case 1=>m2; case _=>if(Trio.kin(m1).length==3) Trio.kin(m1)(rnd.nextInt(3)) else m1 }; z(i)=m*3+z(i)%3; w(i)=m*NM+m3 }; new Sol(s.n,s.h.clone,z,w,s.df,s.dl,s.dh.clone,s.dq.clone) }
		var pool=List[One](); var good=List[One](); var jobs=0; var near=new Array[Int](12); var tunes=0
		while(secs<dd("limit",50)){ jobs+=1
			if(good.nonEmpty&&rnd.nextInt(3)>0){ tunes+=1; val p=good(math.min(rnd.nextInt(good.length),rnd.nextInt(good.length))); val r=make(p.sol,p.turn,true,p.from); r.anneal(dd("tmoves",1e5).toLong,dd("tt",0.25)*(0.4+0.8*rnd.nextDouble()),0.06,false); if(r.best!=null){ val e=r.bestE; r.load(r.best); r.check(); val tx=r.text; if(!good.exists(_.key==tx)){ val (same,other)=good.partition(_.from==p.from); good=(other++(One(e,p.from,p.turn,r.best,tx)::same).sortBy(_.f).take(8)).sortBy(_.f).take(40) } } }
			else { val old=pool.nonEmpty&&rnd.nextInt(2)==0; val p=if(old) pool(math.min(rnd.nextInt(pool.length),rnd.nextInt(pool.length))) else { val i=rnd.nextInt(in.length); One(9,i,in(i)._2,tied(in(i)._1),"") }
				val r=make(p.sol,p.turn,false,p.from); r.anneal(dd("moves",1.5e5).toLong,dd("t0",0.35)*(0.5+rnd.nextDouble()),dd("t1",0.07),true); near(math.min(11,math.round(r.low._1*3).toInt))+=1
				if(r.best!=null){ val s=r.best; r.load(s); r.check(); val tx=r.text; if(!good.exists(_.key==tx)){ val q=make(s,p.turn,true,p.from); good=(One(q.energy,p.from,p.turn,s,tx)::good).sortBy(_.f).take(40); println(s"TRUE [${secs}s] from ${p.from} ${r.sum1}"); println("  "+tx); System.out.flush() } }
				else if(r.near!=null){ val f=r.low._1; r.load(r.near); val tx=r.text; if(!pool.exists(_.key==tx)){ val (same,other)=pool.partition(_.from==p.from); pool=(other++(One(f,p.from,p.turn,r.near,tx)::same).sortBy(_.f).take(4)).sortBy(_.f).take(24) } } } }
		println(s"[${secs}s] jobs $jobs tunes $tunes nearest by thirds ${near.mkString(" ")} good ${good.length}")
		for(p<-pool.take(dd("near",2).toInt)){ val r=make(p.sol,p.turn,false,p.from); println(f"NEAR ${p.f}%.2f from ${p.from} false ${r.pairs} missing ${r.miss} (${(0 until 343).filter(u=>r.A(u)==0).map(u=>names(u/49)+" bell "+(u/7%7+2)+" in "+(u%7+2)).mkString(", ")}) ${r.sum1}"); println("~ "+p.key) }
		for(p<-good.take(dd("top",4).toInt)){ val r=make(p.sol,p.turn,true,p.from); r.bestE=p.f; println(s"BEST from ${p.from} ${r.sum1}"); println("  "+p.key) } }
}
