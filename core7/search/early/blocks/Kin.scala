import T._
import Core._
/** Groups blocks which share most of their leads, and says what the best k substitutions leave out in each group */
object Kin { def main(a:Array[String]):Unit={ val k=a(0).toInt; val ls=a.drop(1).flatMap(f=>scala.io.Source.fromFile(f).getLines()).filter(_.count(_=='@')==2).distinct; val f=new Filler(k,7,1,60000,30); val rnd=new java.util.SplittableRandom(1)
	val bs=ls.map{l=>val s=Sect.parse(l); val c=new Chain(1,50,57,6,1,0.1); c.load(s.n,s.h,s.z); c.square(); (c,(0 until c.n).map(i=>orbit(c.h(i),c.z(i))).toSet,l)}; var groups=List[(Set[Int],List[Int])]()
	for(i<-bs.indices){ val b=bs(i)._2; groups.indexWhere(g=>(g._1&b).size>=24) match { case -1=>groups=groups:+((b,List(i))); case j=>groups=groups.updated(j,(groups(j)._1,i::groups(j)._2)) } }
	println(s"${ls.length} blocks in ${groups.length} families")
	for((b,m)<-groups.sortBy(-_._2.length).take(24)){ var best=99; var txt=""; for(i<-m.take(12)){ val c=bs(i)._1; f.load(c.n,c.h,c.z); f.list(); val v=f.beam(rnd); if(v<best){ best=v; val sd=k%2; val x=(0 until f.bn(sd)).minBy(f.bScore(sd)(_)); txt=(0 until f.missing).filter(q=>(f.bWant(sd)(x)>>>q&1)!=0).map(q=>(0 until 343).find(f.bit(_)==q).get).map(i=>s"${names(i/49)}${(i/7)%7+2}@${i%7+2}").mkString(" ") } }
		println(s"${m.length} blocks, best leaves $best: $txt; coursing sets ${b.map(o=>lhOf(o/NM)(0)/7).map(x=>Seq(x,mulP(pe)(x),mulP(pe)(mulP(pe)(x))).min).toSeq.distinct.sorted.mkString(" ")}") } } }
