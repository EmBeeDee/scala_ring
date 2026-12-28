package net.snowtiger.methodmaker

import net.snowtiger.ringing.{NamedMethod, PN, Row}

/**
 * Currently designed to look for Rapid Wrap Max methods only!
 * @author mark
 */

object PrincipleSearch
{
	val rounds = Row(12)
	val targetLH = Row("234567890ET1")
	//val targetLH = Row("67890ET12345")
	//val targetLH = Row("890ET1234567")
	//val targetLH = Row("T1234567890E")
	val target = targetLH.apply(PN("34567890ET"))

	def main(args: Array[String]): Unit =
	{
		// Search for rapid wrap Maximus methods
		val firstPns = List(PN("x"))
		val pns = new GoodPn(12).oneConsec
		val lhPns = pns.filter(!_.hasConsecutivePlacesWith(PN("3456")))
		val nChanges = 16
		//doSearch((firstPns::List.fill(nChanges-7)(pns))++List(lhPns))
		doSearch(List.fill(nChanges-6)(pns)++List(lhPns))
	}

	def foundMethod(pns: List[PN], score: Int): Unit = {
		if (score<=12)
		{
			val method = NamedMethod("Search", 12, pns ++PN.parse("3456x7890xET"))
			println(score+" "+method.firstLeadHead+" "+method.outputPN())
		}
	}

	def principleSearch(pns: List[PN], nChanges: Int): Unit =
	{
		doSearch(List.fill(nChanges)(pns))
	}

	def doSearch(pathPNs: List[List[PN]]): Unit =
	{
		println
		println("SEARCHING...")
		doSearch(Nil, pathPNs, rounds, Set(rounds), 0)
	}

	def reachable(pos: Int, row: Row, changes: Int): Boolean = {
		val bell = row.bellAt(pos)
		val pos2 = target.placeOf(bell)
		(pos-pos2).abs <= changes
	}

	def reachable(row: Row, changes: Int): Boolean = {
		(1 to 12).forall(reachable(_, row, changes))
	}

	def doSearch(revPNs: List[PN], pnsLeft: List[Seq[PN]], lastRow: Row, rows: Set[Row], score: Int): Unit =
	{
		if (pnsLeft.isEmpty)
			foundMethod(revPNs.reverse, score)
		else
			pnsLeft.head.foreach{ doSearch(_,  revPNs, pnsLeft.tail, lastRow, rows, score) }
	}

	def doSearch(pn: PN, revPNs: List[PN], pnsLeft: List[Seq[PN]], lastRow: Row, rows: Set[Row], score: Int): Unit =
	{
		if (GoodPn.isAllowableConsecutivePn(pn, revPNs))
		{
			val nextRow = lastRow.apply(pn)
			nextRow.coursingScore(4)
			if (!rows(nextRow) && reachable(nextRow, pnsLeft.size))
				doSearch(pn :: revPNs, pnsLeft, nextRow, rows+nextRow, score+pn.nPlaces)
		}
	}


}