import T._
import Sect._
/** For each saved solution, how false the block is without its substitutions, and how much work it leaves out */
object Bare { def main(a:Array[String]):Unit={ val seen=scala.collection.mutable.HashSet[String]()
	for(l<-a.flatMap(f=>scala.io.Source.fromFile(f).getLines()).filter(_.count(_=='@')==2).distinct){ val s=tidy(parse(l)); val r=new Run(1,new Opt(6,171,0,0,0,0,0,0,-1)); r.load(s); val st=(r.pairs,r.miss); val nt=s.subs.map(r.notes(_)).sum
		r.load(new Sol(s.n,s.h,s.z,Array())); val m=(0 until 343).filter(r.A(_)==0); val fix=m.count(i=>wi(i)==1.0); val k=s.z.take(s.n).mkString(","); if(seen.add(k)) println(s"notes $nt repeats ${st._1} missing ${st._2} | block leads ${s.n} repeats ${r.pairs} missing fixed bells $fix others ${m.size-fix} | subs ${s.subs.map(u=>s"${u.l}>${u.x.length}").mkString(" ")} sections ${s.z.take(s.n).count(_%3>0)}") } } }
