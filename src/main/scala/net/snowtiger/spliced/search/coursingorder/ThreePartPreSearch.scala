package net.snowtiger.spliced.search.coursingorder

/**
 * @author mark
 */

object ThreePartPreSearch extends CoursingOrderSearch
{
	val GoodCO = Set("5xxx6", "xxx56", "56xxx", "6xxx5", "65xxx", "x65xx", "xx65x", "6xx5x", "5xx6x", "x5xx6", "x56xx", "xx56x").map{ CoursingOrder(_) }
	val OkCO = Set("5x6xx", "xx5x6", "6x5xx", "x6xx5").map{ CoursingOrder(_) } + ExtraCO
	val ExtraCO = CoursingOrder("xxx65")
	val BadCO = Set("x5xx6", "5xx6x").map(CoursingOrder(_))

	val AllCalls = List(/* Before(),*/ Middle(), Wrong(), Home())

	val Start = CoursingOrder("5xxx6")

	def main(args: Array[String])
	{
		search(Start, Set(Start), Nil, 1)
		//searchBlocksOf3(Set(Start), Set(Start), Map())
	}

	def search(current: CoursingOrder, found: Set[CoursingOrder], revCalls: List[CallType], score: Int)
	{
		def output(calls: List[CallType]) { println(""+score+"/"+found.size+" "+calls.mkString(" ")) }

		for (call <- AllCalls)
		{
			val newCO = call.permute(current)
			if (newCO==Start)
			{
				//if (score+2>=GoodCO.size && found.contains(ExtraCO))
					output((call::revCalls).reverse)
			}
			else if (!found.contains(newCO) && !BadCO.contains(newCO))
			{
				search(newCO, found+newCO, call::revCalls, score+1)
				/*
				if (GoodCO.contains(newCO))
					search(newCO, found+newCO, call::revCalls, score+1)
				else if (OkCO.contains(newCO))
					search(newCO, found+newCO, call::revCalls, score)
			 */
			}
		}
	}

	def searchBlocksOf3(found: Set[CoursingOrder], toExplore: Set[CoursingOrder], calls: Map[CoursingOrder, Set[CallType]]): Unit = {
		for (co <- toExplore) {
			for (call <- AllCalls)
			{
				val co2 = call.permute(co)
				val co3 = call.permute(co2)
				if (!found.contains(co2) && !found.contains(co3)) {
					val newCalls = calls + (co->(calls.getOrElse(co, Set[CallType]()) + call))
					searchBlocksOf3(found+co2+co3, Set(co2,co3), newCalls)
				}
			}
		}
		if (found.size>1)
		{
			def callSort(callType: CallType) = if (callType.name=="H") "Z" else callType.name
			def printCourse(co: CoursingOrder): String = {
				var s = ""
				calls.get(co) match
				{
					case Some(callSet) =>
					{
						for (call <- callSet.toList.sortBy(callSort))
						{
							s += call.name
							val co2 = call.permute(co)
							s += printCourse(co2)
							s += call.name
							val co3 = call.permute(co2)
							s += printCourse(co3)
							s += call.name
						}
					}
					case None => {}
				}
				s
			}
			println(found.size+" "+printCourse(Start))
		}
	}

}

