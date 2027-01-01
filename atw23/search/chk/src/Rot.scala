import net.snowtiger.spliced.atw.anneal._
import net.snowtiger.spliced.atw.construct.CompMusic
import net.snowtiger.ringing._
object Rot { def main(a: Array[String]): Unit = {
  val t = scala.io.Source.fromFile("/tmp/atw23/compositions.md").getLines().toList
  val five = t.drop(t.indexWhere(_.startsWith("## 5")))
  val halves = five.filter(_.matches("""\| [A-Z] \| .*""")).map(_.split('|')(3).trim).mkString(" ")
  val c = AtwComposition(AtwPlan.WholeCourses, halves)
  println("as saved "+c.music+" proved "+c.isProved)
  val rows = c.rows; val heads = c.plan.leadHeads
  def m(start: Row) = { val p = start.toPerm.inverse; rows.map(CompMusic(p, _)).reduce(_+_) }
  val hs = heads.zipWithIndex.map(p=> (m(p._1), AtwPlan.courseLead(p._1).get._2, "head"))
  val es = rows.grouped(32).map(_.last).toList.map(r=> (m(r), 0, "end"))
  def show(xs: Seq[(CompMusic,Int,String)]) = xs.sortBy(-_._1.total).take(6).map(_._1.toString).mkString("  ")
  println("23 course heads: "+show(hs.filter(_._2==0))+"  worst "+hs.filter(_._2==0).map(_._1.total).min)
  println("138 other lead heads: "+show(hs.filter(_._2!=0)))
  println("161 lead ends (rung backwards): "+show(es))
} }
