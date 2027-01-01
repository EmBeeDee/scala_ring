import T._
import Sect._
/** Tries each peal with its substitutions in every choice of parts, and with block and substitution exchanged, and lists the true ones which touch fewest parts */
object Arrange { def main(a:Array[String]):Unit={ val out=scala.collection.mutable.HashMap[String,(Double,String,String,String)]()
	for(l<-a.flatMap(f=>scala.io.Source.fromFile(f).getLines()).filter(_.count(_=='@')==2).distinct){ val s=tidy(parse(l)); val n=s.subs.length
		for(c<-0 until math.pow(3,n).toInt){ val ps=(0 until n).map(i=>c/math.pow(3,i).toInt%3); val t=new Sol(s.n,s.h,s.z,s.subs.zip(ps).map{case(u,p)=>new Sub(p,u.s,u.l,u.x.map(x=>at(p)(back(u.p)(x))),u.q)}); val r=new Run(1,new Opt(6,171,0,0,0,0,0,0,-1)); r.load(t)
			if(r.pairs+r.miss==0) for(i<-0 until r.n if r.h(i)%7==0&&r.free(i);p<-0 until 3){ val ref=at(p)(r.h(i)); val m=musicOf(ref); val v=(0 until R.NR).map(x=>r.I(x)*m(x)).sum; if(v>26){ val q=new Run(1,new Opt(6,171,0.3,0.02,0.5,0,0,0,ref)); q.load(t); val tx=q.text; val parts=ps.distinct.size; out(tx._1)=(-parts*3+v,s"parts touched $parts worth ${"%.1f".format(v)} ${q.sum1} :: ${tx._2}",tx._1,line(t)) } } } }
	println(s"${out.size} true arrangements"); for(x<-out.values.toSeq.sortBy(-_._1).take(150)){ println("ARR "+x._2); println("  "+x._3); println(x._4) } } }
