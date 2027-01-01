import net.snowtiger.spliced.atw.anneal._
object Check4 { def main(a: Array[String]): Unit = {
  val ls = scala.io.Source.fromFile("/tmp/atw23/search/chk/cplans.txt").getLines().toList
  val t = System.currentTimeMillis; var agree = 0; var can = 0; var complete = 0
  for (l <- ls) { val p = AtwPlan(l.drop(2)); if (p.isComplete) complete+= 1; val c = WholeCoursePlanFinder.canStart(p); if (c) can+= 1; if (c==(l.head=='1')) agree+= 1 else println("differs "+l.take(60)) }
  println("plans "+ls.size+" complete "+complete+" can start "+can+" agree with the old check "+agree+" in "+(System.currentTimeMillis-t)+"ms") } }
