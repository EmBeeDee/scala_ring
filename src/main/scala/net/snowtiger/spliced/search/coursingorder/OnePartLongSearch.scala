package net.snowtiger.spliced.search.coursingorder

/**
 * @author mark
 */

object OnePartLongSearch extends CoursingOrderSearch
{
	/** The six in-course coursing orders with the least music: average CompLib score over all leads of the JaddLongLength methods */
	val WorstCO = Set("36452", "25463", "42563", "52643", "26543", "34562").map(CoursingOrder(_))
	val GoodCO = CoursingOrder.positive.toSet -- WorstCO
	val OkCO = CoursingOrder.positive

	//val AllCalls = List(Before(), Middle(), Wrong(), Home())
	val AllCalls = List(Wrong(), Home(), Before())
	//val AllCalls = List(Middle(), Wrong(), Home())

	val Start = CoursingOrder.Start
	val End = Start
	//val Start = CoursingOrder("25346")
	//val End = CoursingOrder("53462")

	def main(args: Array[String])
	{
		//searchOneVisitLimitBadCO(Start, Set(Start), Nil, 0)
		//searchOneVisit(Start, Set(Start), Nil)
		searchAllGoodCO(Start, Set(Start), Nil)
		//searchMultiVisit(Start, Map(), Map(), Set(Start), Home(), Nil)
	}

	val minLen = 59
	val MAX_BAD_CO = 7
	val MIN_LEN_GOOD = 30

	def printComp(calls: List[CallType]): String  =
	{
		var co = Start
		calls.map((x)=> {co = x.permute(co); co}).mkString(" ")
	}

	def searchOneVisit(current: CoursingOrder, found: Set[CoursingOrder], revCalls: List[CallType])
	{
		def output(calls: List[CallType]) {
			if (found.size>=minLen)
				println(""+found.size+" / "+calls.mkString(" ")+" / "+printComp(calls))
		}

		for (call <- AllCalls)
		{
			val newCO = call.permute(current)
			if (newCO==End)
				output((call::revCalls).reverse)
			else if (!found.contains(newCO))
				searchOneVisit(newCO, found+newCO, call::revCalls)
		}
	}

	def searchOneVisitLimitBadCO(current: CoursingOrder, found: Set[CoursingOrder], revCalls: List[CallType], nBadCO: Int)
	{
		def output(calls: List[CallType]) {
			if (found.size-nBadCO>=MIN_LEN_GOOD)
				println(""+found.size+" / "+(found.size-nBadCO)+" / "+calls.mkString(" ")+" / "+printComp(calls))
		}

		for (call <- AllCalls)
		{
			val newCO = call.permute(current)
			if (newCO==End)
				output((call::revCalls).reverse)
			else if (!found.contains(newCO))
			{
				if (GoodCO.contains(newCO))
					searchOneVisitLimitBadCO(newCO, found+newCO, call::revCalls, nBadCO)
				else if (nBadCO<MAX_BAD_CO)
					searchOneVisitLimitBadCO(newCO, found+newCO, call::revCalls, nBadCO+1)
			}
		}
	}

	private lazy val nextGoodCOs = GoodCO.map{(co)=> co -> AllCalls.map(_.permute(co)).filter(GoodCO)}.toMap
	private lazy val previousGoodCOs = GoodCO.map{(co)=> co -> GoodCO.filter(nextGoodCOs(_).contains(co)).toList}.toMap

	/**
	 * Finds callings which visit every good coursing order exactly once, and no others. Abandons a calling as soon as it
	 * leaves some unvisited coursing order with no way in or no way out; without this the search is impracticably slow.
	 */
	def searchAllGoodCO(current: CoursingOrder, found: Set[CoursingOrder], revCalls: List[CallType])
	{
		def isStillToCome(co: CoursingOrder) = co==End || !found.contains(co)

		for (call <- AllCalls)
		{
			val newCO = call.permute(current)
			def canBeEntered(co: CoursingOrder) = previousGoodCOs(co).exists{(from)=> from==newCO || (from!=current && !found.contains(from))}
			def canBeLeft(co: CoursingOrder) = nextGoodCOs(co).exists{(to)=> to!=newCO && isStillToCome(to)}
			def strandsAnotherCO =
				nextGoodCOs(current).exists{(co)=> co!=newCO && isStillToCome(co) && !canBeEntered(co)} ||
				previousGoodCOs(newCO).exists{(co)=> !found.contains(co) && !canBeLeft(co)}

			if (newCO==End)
			{
				if (found.size==GoodCO.size)
				{
					val calls = (call::revCalls).reverse
					println(""+found.size+" / "+calls.mkString(" ")+" / "+printComp(calls))
				}
			}
			else if (GoodCO.contains(newCO) && !found.contains(newCO) && !strandsAnotherCO)
				searchAllGoodCO(newCO, found+newCO, call::revCalls)
		}
	}

	/** This one allows coursing orders to be revisited */
	def searchMultiVisit(current: CoursingOrder, foundStart: Map[CallType,Set[CoursingOrder]], foundEnd: Map[CallType,
			Set[CoursingOrder]],lastCall: CallType, revComp: List[String])
	{
		def output(calls: List[String])
		{
			println(""+calls.size+" "+calls.mkString(" "))
		}

		def search(callPos: OnePartLongSearch.CallType, in: Set[CoursingOrder], out: Set[CoursingOrder], callStr: String, newCO: CoursingOrder): Unit =
		{
			if (newCO == End)
			{
				output((callStr :: revComp).reverse)
			}
			val newFoundStart = foundStart + (lastCall -> (in + current))
			val newFoundEnd = foundEnd + (callPos -> (out + current))
			searchMultiVisit(newCO, newFoundStart, newFoundEnd, callPos, callStr :: revComp)
		}

		for (callPos <- AllCalls)
		{
			val in = foundStart.getOrElse(lastCall, Set[CoursingOrder]())
			val out = foundEnd.getOrElse(callPos, Set[CoursingOrder]())
			if (!in.contains(current) && !out.contains(current))
			{
				search(callPos, in, out, callPos.toString, callPos.permute(current))
				if (callPos.name!="B")
					search(callPos, in, out, callPos.toString+"'", callPos.permuteSingle(current))
			}
		}
	}
}