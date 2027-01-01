package net.snowtiger.spliced.atw.anneal
import net.snowtiger.spliced.atw.construct._
import net.snowtiger.ringing._
object DumpMusic { def main(a: Array[String]): Unit = {
  val id = Row(8).toPerm; val out = new java.io.PrintWriter("/tmp/atw23/search/chk/rowmusic.txt")
  for (r <- MajorRows.rows) { val c = CompMusic(id, r); out.println(r+" "+c.total+" "+c.r5678+" "+(if (c.queens) 1 else 0)+" "+new MethodSliceMusic().add(r).perSlice.values.sum) }
  out.close()
  for (p <- List(AtwPlan.WholeCourses)) for ((l, m) <- p.letters.zip(p.methodLeads)) println(l+" "+m.lhGroup+" rows "+m.rows.take(4).mkString(" ")+" halfleads "+m.halfleads)
} }
