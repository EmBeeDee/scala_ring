import net.snowtiger.spliced.atw.anneal._
object Show { def main(a: Array[String]): Unit = for (l <- scala.io.Source.fromFile(a(0)).getLines()) { val x = l.split('|'); val p = AtwPlan(x(0)); val c = AtwComposition(p, x(1)); println((if (c.isProved && p.isComplete) "PROVED " else "FALSE ")+c+"\n") } }
