package net.snowtiger.spliced.search.coursingorder

/**
 * @author mark
 */

object CoursingOrderPrinter
{
	def main(args: Array[String]): Unit =
	{
		//val touch = "BBBWH BW BBWH BBW BBB M H BBBWH B MBBH W BBB MBBBH BW BBB MBBBBBH BBBWH BBW BBB MBBBBBH"
		val touch = "B B B B W B B B B W B B B B W B B B H W B H H W H B H B H W W B B B B H W W B H H B W B W B B B B H W W B W B B B B H W"
		printCOs(CoursingOrder.Start, touch)
		val cosInTouch = genCOs(CoursingOrder.Start,touch)
		val cosAsSet = cosInTouch.toSet
		println("Touch length = "+cosInTouch.size+" distinct COs = "+cosAsSet.size)
		val all = CoursingOrder.positive.toSet
		val missing = all -- cosAsSet
		println("Missing COs:")
		missing.foreach(println)
	}

	/** Can't do singles or tenors split */
	def printCOs(start: CoursingOrder, touch: String): Unit = {
		var co = start
		println("  "+co)
		for (c<-touch) {
			if (!c.isWhitespace) {
				co = co.call(""+c)
				println(c+" "+co)
			}
		}
	}

	def genCOs(start: CoursingOrder, touch: String): List[CoursingOrder] = {
		var rev = List[CoursingOrder]()
		var co = start
		for (c<-touch) {
			if (!c.isWhitespace) {
				rev = co::rev
				co = co.call(""+c)
			}
		}
		rev = co::rev
		rev.reverse
	}
}