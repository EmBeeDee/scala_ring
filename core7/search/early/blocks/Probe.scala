import T._
import Core._
/** Checks the filler against known peals, and times the two halves */
object Probe { def main(a:Array[String]):Unit={ val ls=a.drop(1).flatMap(f=>scala.io.Source.fromFile(f).getLines()).filter(_.count(_=='@')==2).distinct; val nd=a(0).toInt; println(s"neighbours of a lead ${nb.map(_.length).sum/nb.length}, of an orbit ${nbr.map(_.length).sum/nbr.length}")
	val seen=scala.collection.mutable.HashSet[Long](); for(l<-ls){ val s=Sect.tidy(Sect.parse(l)); val c=new Chain(1,49,57,1,1,0); c.load(s.n,s.h,s.z); c.square(); if(seen.add(c.hash)){ val r=new Sect.Run(1,new Sect.Opt(6,171,0,0,0,0,0,0,-1)); r.load(s); val k=s.subs.map(r.notes(_)).sum
		val f=new Filler(k,8,nd,60000); val t0=System.nanoTime; for(i<-0 until 20){ f.load(c.n,c.h,c.z); f.list() }; val t1=System.nanoTime; val g=f.greedy(); val sol=f.solve(20000000L); val t2=System.nanoTime
		println(f"notes $k repeats ${r.pairs} missing ${r.miss} | n ${c.n} pairs ${c.pairs} lost ${c.lost} missing ${f.missing} fills ${f.nf} bound ${f.bound(k)} greedy leaves $g | solutions ${sol.length} least ${f.least} nodes ${f.nodes} list ${(t1-t0)/20000}us solve ${(t2-t1)/1000}us")
		for(x<-sol.take(1)){ val q=new Sect.Run(1,new Sect.Opt(6,171,0,0,0,0,0,0,-1)); q.load(f.solution(x)); q.check(); require(q.pairs+q.miss==0,"not true") } } } } }
