package net.snowtiger.spliced.search.coursingorder


/**
 * @author mark
 */

object TwoPartPreSearch extends CoursingOrderSearch
{
	//val GoodCO = Set("4eooe", "e4eoo", "e4ooe", "o4eoe", "eo4oe", "ee4oo", "oo4ee", "ooe4e", "eoo4e", "eooe4", "eooe4").map{ CoursingOrder(_) }
	//val OkCO = Set("e4oeo", "o4oee", "oe4eo", "oe4oe", "eo4eo", "oe4eo", "eoe4o", "oeo4e", "eeo4o").map{ CoursingOrder(_) }
	//val Start = CoursingOrder("ooe4e")

	val GoodCO = Set("Bs2sB", "B2ssB", "Bss2B", "BssB2", "BBss2", "BBs2s", "BB2ss", "sBBs2", "2BssB", "2sBBs", "2ssBB", "s2sBB", "2ssBB").map{ CoursingOrder(_) }
	val OkCO = Set().map{ CoursingOrder(_) }
	val Start = CoursingOrder("Bs2sB")

	val AllCalls = List(Before(), Middle(), Wrong(), Home())

	//val Start = CO("ooe4e")

	def main(args: Array[String])
	{
		search(Start, Set(Start), Nil, 1)
	}

	def search(current: CoursingOrder, found: Set[CoursingOrder], revCalls: List[CallType], score: Int)
	{
		def output(calls: List[CallType]) {
			val rounds = CoursingOrder("53246")
			var co = rounds
			for (call <- calls) {
				co = call.permute(co)
			}
			if (co!=rounds)
				println(""+score+"/"+found.size+" "+calls.mkString(" ")+" "+co)
		}

		for (call <- AllCalls)
		{
			val newCO = call.permute(current)
			if (newCO==Start)
			{
				if (score>=GoodCO.size-7)
					output((call::revCalls).reverse)
			}
			else if (!found.contains(newCO) && found.size<GoodCO.size+0)
			{
				if (GoodCO.contains(newCO))
					search(newCO, found+newCO, call::revCalls, score+1)
				else if (OkCO.contains(newCO))
					search(newCO, found+newCO, call::revCalls, score)
			}
		}
	}

}