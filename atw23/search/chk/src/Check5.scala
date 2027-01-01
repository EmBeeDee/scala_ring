import net.snowtiger.spliced.atw.anneal._
import net.snowtiger.ringing.PN
import scala.util.Random
object Check5 {
  def load(name: String) = { val pn = scala.collection.mutable.Map[String,PN](); def p(s: String) = PN.parseToList(s, 8).map(x=> pn.getOrElseUpdate(x.toString, x))
    val m = scala.io.Source.fromFile("/tmp/atw23/search/chk/"+name+".txt").getLines().map(l=> l.head->p(l.drop(2))).toList.groupMap(_._1)(_._2)
    new MethodTables(if (name=="mb") AtwPlan.MythicalBeasts else AtwPlan.WholeCourses, m) }
  def main(a: Array[String]): Unit = {
    val t0 = System.currentTimeMillis; def el = "%.1f".format((System.currentTimeMillis-t0)/1000.0)
    val tb = load(a(0)); println("CHK "+el+" tables "+tb.size)
    val comps = scala.io.Source.fromFile("/tmp/atw23/search/chk/comps.txt").getLines().toList.map{l=> val x = l.split('|'); AtwComposition(AtwPlan(x(0)), x(1))}
    val c = if (a(0)=="mb") comps(1) else comps(3)
    val known = tb.plan.letters.indices.toVector.map(i=> tb.options(i).find(_.halfLead==c.methods(tb.plan.letters(i))).get)
    val lock = new Object
    val ts = (0 until a(1).toInt).map(n=> new Thread(()=> { val bw = MusicWeights(a(3).toDouble,1,1); val end = System.currentTimeMillis+a(2).toInt*1000L; var bestV = 0.0; var acc = 0; var rounds = 0
      new CompositionImprover(tb, bw, new Random(n+a(4).toInt)).improve(known, ()=> { rounds+= 1; System.currentTimeMillis>end }){ c=> acc+= 1; val v = bw.value(tb.score(c, bw)); if (v>bestV) { bestV = v; lock.synchronized { println("CHK "+el+" thread "+n+" "+tb.score(c, bw)+" value %.1f".format(v)) } } }
      println("CHK thread "+n+" rounds "+rounds+" accepted "+acc) }))
    ts.foreach(_.start()); ts.foreach(_.join())
  }
}
