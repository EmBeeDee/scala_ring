package net.snowtiger.spliced.search.coursingorder

/**
 * @author mark
 */

object OnePartLongSearch extends CoursingOrderSearch
{
	val GoodCO = Set("23456", "23564", "24365", "24536", "24653", "25346", "26435",
		"32465", "34256", "35426", "35642", "42356", "43265", "46532",
		"52436", "53246", "53462", "54326", "54632", "56234", "56342", "56423",
		"62345", "62453", "63425", "63542", "64235", "64352", "65243", "65324", "65432").map(CoursingOrder(_))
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
		searchOneVisit(Start, Set(Start), Nil)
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