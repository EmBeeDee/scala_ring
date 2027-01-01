package net.snowtiger.spliced.atw.probe

import net.snowtiger.spliced.atw._

object Pipeline
{
	def main(args: Array[String]): Unit =
	{
		MatchCallingToSplices.major("mythical.txt", 5, 6)
	}
}

object Spaces
{
	def main(args: Array[String]): Unit =
	{
		val comp = AtwMethodBuilder.comps.head
		println("spliced sizes "+comp.courses.map(c=> c.spliceList.groupBy(_.size).view.mapValues(_.size).toMap))
		def space(name: String, lhg8: Char, m: (String,Int)*) =
		{
			val structures = comp.courses.map{c=> AtwMethodBuilder.determineMostVariedSuitableSplices(c)}
			val s = AtwMethodBuilder.SpliceSpace(name, 1, lhg8, m.toMap)
			var n = 0
			val all = scala.collection.mutable.ListBuffer[List[List[String]]]()
			var more = true
			while (more)
				try { n+= 1; all+= AtwMethodBuilder.SpliceSpace(name, n, lhg8, m.toMap).splices(comp) }
				catch { case _: IndexOutOfBoundsException => more = false }
			println("SPACE "+name+" "+all.size)
			for ((x,i) <- all.zipWithIndex) println("  "+(i+1)+" "+x.map(_.mkString).mkString(" "))
		}
		space("l", 'g', "a"->4, "b"->6, "c"->2, "d"->2, "e"->2, "f"->6, "g"->1)
		space("m", 'j', "a"->3, "b"->6, "c"->2, "d"->2, "e"->2, "f"->7, "j"->1)
		space("n", 'l', "a"->4, "b"->6, "c"->1, "d"->2, "e"->2, "f"->7, "l"->1)
		space("o", 'h', "a"->4, "b"->7, "c"->1, "d"->2, "e"->2, "f"->6, "h"->1)
		space("p", 'k', "a"->4, "b"->7, "c"->2, "d"->2, "e"->1, "f"->6, "k"->1)
		space("q", 'h', "a"->5, "b"->5, "c"->2, "d"->2, "e"->2, "f"->6, "h"->1)
		space("r", 'k', "a"->4, "b"->5, "c"->2, "d"->2, "e"->2, "f"->7, "k"->1)
	}
}
