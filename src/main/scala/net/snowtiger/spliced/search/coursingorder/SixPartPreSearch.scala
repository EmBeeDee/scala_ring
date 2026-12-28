package net.snowtiger.spliced.search.coursingorder

/**
 * @author mark
 */

object SixPartPreSearch extends CoursingOrderSearch
{
	val GoodCO = Set("ZxxxZ", "xxxZZ", "ZZxxx", "xZZxx", "xxZZx", "ZxxZx", "xZxxZ").map{ CoursingOrder(_) }

	//val AllCalls = List(Wrong(), Before(), Middle(), Home())
	val AllCalls = List(Wrong(), Middle(), Home())

	val Start = CoursingOrder("ZxxxZ")

	def main(args: Array[String])
	{
		search(Start, Set(Start), Nil, 1)
	}

	def search(current: CoursingOrder, found: Set[CoursingOrder], revCalls: List[CallType], score: Int)
	{
		def output(calls: List[CallType]) { println(""+score+"/"+found.size+" "+calls.mkString(" ")) }

		for (call <- AllCalls)
		{
			val newCO = call.permute(current)
			if (newCO==Start)
			{
				if (score==GoodCO.size)
					output((call::revCalls).reverse)
			}
			else if (!found.contains(newCO))
			{
				if (GoodCO.contains(newCO))
					search(newCO, found+newCO, call::revCalls, score+1)
				else
					search(newCO, found+newCO, call::revCalls, score)
			}
		}
	}

}

