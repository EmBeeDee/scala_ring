package net.snowtiger.spliced.atw.probe

import scala.util.Random

/** How often two random methods in each pair of positions are true together, before any pruning. */
object PairTest
{
	def main(args: Array[String]): Unit =
	{
		val t = ColumnTables.build(Plans.newPlan(System.getProperty("line","0").toInt))
		val rnd = new Random(1)
		val cols = t.columns.map(cs=> rnd.shuffle(cs.toList).take(3000).toArray)
		val occ = new Array[Boolean](40320)
		println("\nPAIRS "+t.lhgs.mkString)
		for (i <- cols.indices)
		{
			val row = for (j <- cols.indices) yield
				if (j<=i) "" else
				{
					var ok = 0; var all = 0
					for (a <- cols(i).take(250))
					{
						for (x <- a.rows) occ(x) = true
						for (b <- cols(j)) { all+= 1; var k = 0; val r = b.rows; while (k<r.length && !occ(r(k))) k+= 1; if (k==r.length) ok+= 1 }
						for (x <- a.rows) occ(x) = false
					}
					if (ok==0) "0" else "%.4f".format(ok.toDouble/all)
				}
			println("PAIR "+i+t.lhgs(i)+" "+row.mkString(" "))
		}
	}
}
