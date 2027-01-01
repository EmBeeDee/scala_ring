import net.snowtiger.spliced.atw.anneal._
import net.snowtiger.ringing._
import scala.util.Random
object Check1 {
  def main(a: Array[String]): Unit = {
    val comps = scala.io.Source.fromFile("/tmp/atw23/search/chk/comps.txt").getLines().toList.map{l=> val x = l.split('|'); AtwComposition(AtwPlan(x(0)), x(1))}
    for (c <- comps) { val t = System.currentTimeMillis; println(c.toString.takeWhile(_!='\n')+" complete plan "+c.plan.isComplete+" lines "+c.differentLeads+" "+(System.currentTimeMillis-t)+"ms") }
    println(comps(0))
    println("MB plan same as the constant "+(comps(0).plan==AtwPlan.MythicalBeasts))
    for ((group,name) <- List(List(comps(0),comps(1),comps(4))->"MB", List(comps(3))->"new")) {
      val t = System.currentTimeMillis
      val hl = group.head.plan.letters.map(l=> l->group.map(_.methods(l)).distinct).toMap
      val tb = new MethodTables(group.head.plan, hl)
      println(name+" options "+tb.size+" marks "+tb.nMarks+" starts "+tb.nStarts+" "+(System.currentTimeMillis-t)+"ms")
      for (c <- group) { val chosen = tb.plan.letters.indices.map(i=> tb.options(i).find(_.halfLead==c.methods(tb.plan.letters(i))).getOrElse{println("missing "+tb.plan.letters(i)); tb.options(i)(0)})
        println("  score "+tb.score(chosen, MusicWeights(0.1,1,1))+" complete "+tb.isComplete(chosen)) }
    }
  }
}
object Check2 {
  def main(a: Array[String]): Unit = {
    val t0 = System.currentTimeMillis; def el = (System.currentTimeMillis-t0)/1000.0
    val f = new WholeCoursePlanFinder(new Random(a(0).toInt))
    val end = t0+a(1).toInt*1000L; var n = 0
    while (System.currentTimeMillis<end) { val p = f.findPlan(); n+= 1; println(p) }
    println("plans "+n+" in "+el)
  }
}
