import T._
import Sect._
/** Lists the leads which repeat in each near miss, and how many leads of each method may be rung in all three parts */
object Why { def main(a:Array[String]):Unit={
	for(m<-0 until NM){ val c=(2 to 8).map(p=>(0 until 280).count(o=>lh(lhOf(o)(0)).indexOf(8)+1==p&& !selfFalse(o*NM+m))); println(s"${names(m)} leads of 40 which are true in three parts, by place of the tenor 2-8: ${c.mkString(" ")}") }
	val seen=scala.collection.mutable.HashMap[String,Int]().withDefaultValue(0)
	for(l<-a.flatMap(f=>scala.io.Source.fromFile(f).getLines()).filter(_.count(_=='@')==2).distinct){ val s=tidy(parse(l)); val r=new Run(1,new Opt(6,171,0,0,0,0,0,0,-1)); r.load(s); if(r.pairs>0&&r.pairs<=2&&r.miss==0){ val on=(0 until R.NR).filter(r.I(_)>0); def show(x:Int)={ val h=x/NM; val w=(0 until 3).flatMap(p=>(0 until r.n).filter(i=>at(p)(r.h(i))==h&& !r.subs.exists(u=>u.p==p&&u.s<=i&&i<u.e)&&r.z(i)/3==x%NM).map(i=>s"block part ${p+1} lead $i")++r.subs.filter(u=>u.p==p).flatMap(u=>u.x.indices.filter(i=>u.x(i)==h&&u.q(i)/3==x%NM).map(i=>s"subst part ${p+1}"))); s"${names(x%NM)} ${lh(h).mkString} (${w.mkString})" }
		for(x<-on;y<-Trio.nb(x) if y>x&&r.I(y)>0){ val t=if(orb(x/NM)==orb(y/NM)&&x%NM==y%NM) "same lead in two parts" else "different leads"; seen(s"${names(x%NM)}${names(y%NM)} $t")+=1; if(seen.values.sum<=12) println(s"notes ${s.subs.map(r.notes(_)).sum}: ${show(x)} against ${show(y)}: $t") } } }
	println(seen.toSeq.sortBy(-_._2).mkString("  ")) } }
