package net.snowtiger.spliced.search.coursingorder

import net.snowtiger.ringing.Perm

/**
 * Searches for one-part touches where coursing orders are false against each other by one or more
 * CO transpositions.
 *
 * @author mark
 */

object OnePartFalseSearch extends CoursingOrderSearch
{
	// E.g. Perm("54321") means COs are false against their reverse - 53246 false against 64235
	val FalsePerms = Set(Perm("54321"))
	val CO = CoursingOrder.positive

	//val AllCalls = List(Before(), Middle(), Wrong(), Home())
	val AllCalls = List(Middle(), Wrong(), Home())

	val Start = CoursingOrder.Start
	val End = Start
	//val Start = CoursingOrder("25346")
	//val End = CoursingOrder("53462")

	def main(args: Array[String])
	{
		searchOneVisit(Start, Set(Start), Nil)
	}

	val minLen = 30 // 59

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
			else if (!found.contains(newCO) && FalsePerms.forall(p=> !found.contains(newCO.permBy(p))))
				searchOneVisit(newCO, found+newCO, call::revCalls)
		}
	}

}