import T._
import Core._
/** Says which pieces of work the best sets of k substitutions leave out */
object Left { def main(a:Array[String]):Unit={ val k=a(0).toInt; val ls=a.drop(1).flatMap(f=>scala.io.Source.fromFile(f).getLines()).filter(_.count(_=='@')==2).distinct; val f=new Filler(k,9,2,120000,120); val rnd=new java.util.SplittableRandom(1); val pat=scala.collection.mutable.HashMap[String,Int]().withDefaultValue(0); val lens=scala.collection.mutable.HashMap[String,Int]().withDefaultValue(0); var shown=0
	for(l<-ls.take(80)){ val s=Sect.parse(l); val c=new Chain(1,50,57,6,1,0.1); c.load(s.n,s.h,s.z); c.square(); f.load(c.n,c.h,c.z); f.list(); val b=f.beam(rnd); val side=k%2
		val sets=(0 until f.bn(side)).map{x=>val pk=(0 until k).map(y=>f.bPick(side)(x)(y)); val r=new Sect.Run(1,new Sect.Opt(6,171,0,0,0,0,0,0,-1)); r.load(f.solution(pk.map(q=>(f.fills(q/3),q%3)).toArray)); (r,pk) }.filter(_._1.miss<=math.max(2,b))
		for((r,pk)<-sets.take(6)){ val m=(0 until 343).filter(i=>r.A(i)==0&&(i/7)%7<6).map(i=>s"${names(i/49)}: bell ${(i/7)%7+2} place ${i%7+2}"); pat(m.map(_.replaceAll("place.*","")).mkString(", "))+=1; if(shown<14){ shown+=1; println(s"left $b repeats ${r.pairs} | ${m.mkString(", ")} | leads by method ${(0 until NM).map(i=>names(i)+r.cnt(i)).mkString(" ")} total ${r.leads}") } } }
	pat.toSeq.sortBy(-_._2).take(16).foreach{case(x,n)=>println(s"$n  $x")} } }
