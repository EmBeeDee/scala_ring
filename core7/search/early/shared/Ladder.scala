import T._
import java.util.SplittableRandom

/** Copies of the wider search at a ladder of temperatures which swap places; every true peal met is improved for music */
object Ladder { def main(a:Array[String]):Unit={ val z=System.nanoTime; val g=a.map(_.split("=")).filter(_.length==2).map(x=>x(0)->x(1)).toMap; def dd(k:String,v:Double)=g.get(k).map(_.toDouble).getOrElse(v); def secs=(System.nanoTime-z)/1000000000
	val seed=dd("seed",1).toLong; val rnd=new SplittableRandom(seed*77); val R=dd("copies",10).toInt; val lo=dd("t1",0.15); val hi=dd("t0",0.45); val ts=Array.tabulate(R)(i=>lo*math.pow(hi/lo,i.toDouble/(R-1).max(1))); val limit=dd("limit",45); val step=dd("step",1000).toLong; val every=dd("every",1e9)
	val rs=Array.tabulate(R)(i=>{ val r=new Vary.Run(seed*1000+i,1+(seed%2).toInt,dd("lo",53).toInt,dd("hi",54).toInt,dd("wF",0.33),dd("wR",0.34),dd("wK",0.02),dd("wV",0.05),dd("wS",0.1),dd("wM",0),dd("wC",0),dd("wBal",0)); r.random(54); r })
	val sE=new Array[Double](R); val sF=new Array[Double](R); val sw=new Array[Double](R); val trips=new Array[Int](R); val from=new Array[Int](R); var it=0L; var last=0L; var low=1e9; var out=""; var got=0; val met=scala.collection.mutable.HashSet[String]()
	def show()={ println(s"[${secs}s] rounds $it lowest $low $out; peals $got"); println("  "+(0 until R).map(i=>f"${ts(i)}%.3f:E${sE(i)/it}%.1f/f${sF(i)/it}%.1f/s${sw(i)/it*2}%.2f").mkString(" ")); System.out.flush() }
	while(secs<limit){ it+=1; for(i<-0 until R){ val r=rs(i); r.anneal(step,ts(i),ts(i),true); val e=r.energy; sE(i)+=e; sF(i)+=r.pairs/3.0+r.lack; if(r.low._1<low-1e-9){ low=r.low._1; out=r.low._2 }
			if(r.best!=null){ val b=r.best; val here=r.snap; r.load(b); val tx=r.text; if(met.add(tx)){ got+=1; println(s"TRUE [${secs}s] ${r.sum1}"); println("  "+tx)
				if(dd("pol",1)>0){ val p=new Vary.Run(seed*31+got,1+(seed%2).toInt,dd("lo",53).toInt,dd("hi",54).toInt,dd("wF",0.33),dd("wR",0.34),dd("wK",0.02),dd("pV",0.05),dd("pS",0.15),dd("pM",0.03),dd("pC",0.03),dd("pB",0.05)); p.load(b); p.anneal(dd("pmoves",5e5).toLong,dd("p0",0.25),dd("p1",0.1),false); if(p.best!=null){ p.load(p.best); println(s"POLISHED ${p.sum1}"); println("  "+p.text) } }; System.out.flush() }; r.load(here); r.best=null; r.bestE=1e9 } }
		for(i<-(it%2).toInt until R-1 by 2){ val d=(1/ts(i)-1/ts(i+1))*(rs(i).energy-rs(i+1).energy); if(d>=0||rnd.nextDouble()<math.exp(d)){ val x=rs(i); rs(i)=rs(i+1); rs(i+1)=x; sw(i)+=1 } }
		if(secs-last>=every){ last=secs; show() } }
	show() }
}
