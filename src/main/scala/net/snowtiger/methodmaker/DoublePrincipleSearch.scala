package net.snowtiger.methodmaker

import net.snowtiger.ringing.{NamedMethod, PN, Row}

/**
 * Designed to look for Double Maximus principles as per request by Mark Shepherd 2025
 *
 * @author mark
 */

object DoublePrincipleSearch
{
	val nbells = 12
	val rounds = Row(nbells)
	val goodPn = new GoodPn(nbells)
	val pns = (PN("x") :: (goodPn.noConsec.filter(_.nPlaces == 2))) ++ (goodPn.oneConsec.filter(_.nPlaces == 4))
	val doublePns = pns.filter(pn => pn == pn.reverse(nbells))
	val reversedPns = pns.map(pn => Tuple2(pn, pn.reverse(nbells))).toMap

	val changesInQuarterLead = 4
	val requiredScorePerRow = 0
	val minScore = 100

	var maxScore = 0

	def main(args: Array[String]): Unit =
	{
		//foundMethod(PN.parse("-45T-34.5T-45-56-67-78-89-8.90-89-0", nbells).toList, PN("3T"), 0)
		maxScore = 0
		principleSearch()
		println("Max score found = " + maxScore)
	}

	def foundMethod(hlpns: List[PN], lePn: PN, score: Int): Unit =
	{
		val method = NamedMethod("Search", nbells, hlpns, lePn)
		if (method.isTrue)
		{
			val totalScore = method.fullCourse.map(rowScore).sum
			if (totalScore >= minScore)
			{
				println(totalScore + " " + method.firstLeadHead + " " + method.nLeads + " " + method.outputPN())
				maxScore = maxScore.max(totalScore)
			}
		}
	}

	def acceptableLH(lh: Row) =
	{
		def fourBellGroup(row: Row) = (row.biggestBell - row.smallestBell) == 3

		fourBellGroup(lh.extract(1, 4)) && fourBellGroup(lh.extract(5, 8)) && fourBellGroup(lh.extract(9, 12)) &&
				lh.bellAt(1) > 4 && (lh.bellAt(5) < 5 || lh.bellAt(5) > 8) && lh.bellAt(12) < 9
		// lh.cycleSizes==List(6,6)
	}

	def rowScore(row: Row): Int = row.coursingScorePrinciple(4) // + row.countRunPositions(5)

	def principleSearch(): Unit =
	{
		println
		println("SEARCHING...")
		//doSearch(Nil, rounds, Set(rounds), 0)
		doSearchRotated(Nil, rounds, Set(rounds), 0)
	}

	def doSearch(revPNs: List[PN], lastRow: Row, rows: Set[Row], score: Int): Unit =
	{
		if (revPNs.size == changesInQuarterLead)
			expandQuarterLead(revPNs, lastRow, rows, score)
		else
		{
			val pnsToSearch = if (revPNs.size == changesInQuarterLead - 1) doublePns else pns
			pnsToSearch.foreach{ pn =>
				if (GoodPn.isAllowableConsecutivePn(pn, revPNs))
				{
					val nextRow = lastRow.apply(pn)
					val nextScore = score + rowScore(nextRow)
					if (!rows(nextRow) && nextScore > requiredScorePerRow * (revPNs.size + 1))
						doSearch(pn :: revPNs, nextRow, rows + nextRow, nextScore)
				}
			}
		}
	}

	def expandQuarterLead(revPNs: List[PN], lastRow: Row, rows: Set[Row], score: Int): Unit =
	{
		var hlRows = rows
		var totalScore = score
		var halfLead = revPNs
		var row = lastRow
		for (pn <- revPNs.tail)
		{
			val revPn = reversedPns(pn)
			row = row.apply(revPn)
			totalScore += rowScore(row)
			hlRows += row
			halfLead = revPn :: halfLead
		}
		if (hlRows.size == changesInQuarterLead * 2 && totalScore > changesInQuarterLead * 2 * requiredScorePerRow)
		{
			for (hlpn <- pns.filter(pn => GoodPn.isAllowableConsecutivePn(pn, halfLead)))
			{
				val hl = row.apply(hlpn)
				if (!hlRows(hl))
				{
					val maybeLE = Row(nbells).reflectAroundPivot(row, hl)
					if (maybeLE.isDefined)
					{
						val le = maybeLE.get
						if (!hlRows(le))
						{
							val lepn = hlpn.reverse(nbells)
							val lh = le.apply(lepn)
							if (!hlRows(lh) && acceptableLH(lh))
							{
								foundMethod((hlpn :: halfLead).reverse, lepn, score)
							}
						}

					}
				}
			}
		}
	}

	/** This one searches for rotated Double methods, where the first and second quarter-leads
	 * are vertical reflections of each other, and the first and second half-leads are
	 * horizontal reflections. However we effectively start with the QL.
	 * This contrasts to the normal Double start where the first and second quarter-leads are
	 * the horizontal reflections, and the half leads the vertical. */
	def doSearchRotated(revPNs: List[PN], lastRow: Row, rows: Set[Row], score: Int): Unit =
	{
		if (revPNs.size == changesInQuarterLead)
			expandRotatedQuarterLead(revPNs, lastRow, rows, score)
		else (if (revPNs.size==0) doublePns else pns).foreach
			{ pn =>
				if (GoodPn.isAllowableConsecutivePn(pn, revPNs))
				{
					val nextRow = lastRow.apply(pn)
					val nextScore = score + rowScore(nextRow)
					if (!rows(nextRow) && nextScore > requiredScorePerRow * (revPNs.size + 1))
						doSearchRotated(pn :: revPNs, nextRow, rows + nextRow, nextScore)
				}
			}
	}

	def expandRotatedQuarterLead(revPNs: List[PN], lastRow: Row, rows: Set[Row], score: Int): Unit =
	{
		for (lhpn <- pns.filter(pn => GoodPn.isAllowableConsecutivePn(pn, revPNs))) {
			var row = lastRow
			var revHlPN = lhpn::revPNs
			row = row.apply(lhpn)
			for (pn <- revPNs) {
				revHlPN = pn::revHlPN
				row = row.apply(pn)
			}
			var revLeadPN = revHlPN
			for (pn <- revHlPN.tail.reverse.tail.reverse){
				val revPn = reversedPns(pn)
				revLeadPN = revPn::revLeadPN
				row = row.apply(revPn)
			}
			if (acceptableLH(row))
				foundRotatedMethod(revLeadPN.reverse, score)
		}
	}

	def foundRotatedMethod(leadpns: List[PN], score: Int): Unit =
	{
		val method = NamedMethod("Search", nbells, leadpns)
		if (method.isTrue)
		{
			val totalScore = method.fullCourse.map(rowScore).sum
			if (totalScore >= minScore)
			{
				println(totalScore + " " + method.firstLeadHead + " " + method.nLeads + " " + method.outputPN())
				maxScore = maxScore.max(totalScore)
			}
		}
	}


}