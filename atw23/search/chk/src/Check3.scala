import net.snowtiger.spliced.atw.anneal._
import scala.util.Random
object Check3 {
  def main(a: Array[String]): Unit = {
    val t0 = System.currentTimeMillis; def el = "%.1f".format((System.currentTimeMillis-t0)/1000.0)
    val w = MusicWeights(0.1,1,1)
    val tb = if (a(0)=="mb") MethodTables.build(AtwPlan.MythicalBeasts, Map('L' -> "-38-14-56-16-12-58-14-58")) else MethodTables.build(AtwPlan.WholeCourses, Map())
    println("\nCHK "+el+" tables "+tb.size+": "+tb.plan.letters.zip(tb.options.map(_.length)).mkString(" "))
    val comps = scala.io.Source.fromFile("/tmp/atw23/search/chk/comps.txt").getLines().toList.map{l=> val x = l.split('|'); AtwComposition(AtwPlan(x(0)), x(1))}
    val known = (if (a(0)=="mb") comps.take(2) else List(comps(3))).map(c=> tb.plan.letters.indices.toVector.map(i=> tb.options(i).find(_.halfLead==c.methods(tb.plan.letters(i))).getOrElse{println("CHK missing "+tb.plan.letters(i)); tb.options(i)(0)}))
    for (k <- known) println("CHK known "+tb.score(k, w)+" complete "+tb.isComplete(k))
    val s = new Atw23Search(tb, w, a(1).toInt, a(4).toLong)
    println("CHK "+el+" improving")
    val lock = new Object
    val ts = (0 until a(1).toInt).map(n=> new Thread(()=> { val b = List(0.05,0.1,0.3).apply(n%3); val bw = w.copy(methodMusic = b); val end = System.currentTimeMillis+a(2).toInt*1000L; var bestV = 0.0; var acc = 0
      new CompositionImprover(tb, bw, new Random(n)).improve(known.last, ()=> System.currentTimeMillis>end){ c=> acc+= 1; val v = bw.value(tb.score(c, bw)); if (v>bestV) { bestV = v; lock.synchronized { println("CHK "+el+" weight "+b+" "+tb.score(c, bw)+" proved "+tb.composition(c).isProved) } } }
      println("CHK weight "+b+" accepted "+acc) }))
    ts.foreach(_.start()); ts.foreach(_.join())
    println("CHK "+el+" annealing")
    s.anneal(a(3).toInt, a(5).toLong*1000000)
    s.improve(25)
    println("CHK "+el+" done"); for (b <- s.best) println("CHK best "+b._1+" proved "+tb.composition(b._2).isProved)
    if (s.best.nonEmpty) println(tb.composition(s.best.head._2))
  }
}
