package net.snowtiger.spliced.atw.anneal
import net.snowtiger.spliced.search.coursingorder.CoursingOrder
import scala.util.Random
object Nines { def main(a: Array[String]): Unit = {
  val names = (CoursingOrder.positive++CoursingOrder.negative).map(_.raw).toVector
  val f = new WholeCoursePlanFinder(new Random(11)); val end = System.currentTimeMillis+40000; var tries = 0; var n = 0
  while (System.currentTimeMillis<end) { tries+= 1; for (b <- f.growNineBlock()) { n+= 1; println("NINE "+b.methods.map(_.map(names(_)).mkString(",")).mkString(" ")) } }
  println("tries "+tries+" found "+n) } }
