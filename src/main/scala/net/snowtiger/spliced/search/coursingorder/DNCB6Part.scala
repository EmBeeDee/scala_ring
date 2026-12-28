package net.snowtiger.spliced.search.coursingorder

/**
 * @author mark
 */

object DNCB6Part extends CoursingOrderSearch
{
	def main(args: Array[String])
	{
		searchMultiVisit(Start, Map(), Out(), Nil, 0, 0, 0, 0)
	}

	val Start = CoursingOrder("ZxxxZ")

	val courseSegmentOrder: Map[CallType,CallType] = Map(In()->Fifths(), Fifths()->Out(), Out()->In())
	//val disjointSegments: Map[CallType,CallType] = Map(Home()->Home(), Wrong()->Wrong(), Before()->Wrong(), Middle()->Middle())

	/** 4runs = 2, 5runs = 3 */
	val segmentMusic: Map[CallType,Map[CoursingOrder,Int]] =
		Map(Out() -> Map(
			CoursingOrder("ZZxxx")->(7+6),
			CoursingOrder("ZxZxx")->2,
			CoursingOrder("ZxxZx")->2,
			CoursingOrder("ZxxxZ")->(7+6),
			CoursingOrder("xZZxx")->0,
			CoursingOrder("xZxZx")->0,
			CoursingOrder("xZxxZ")->4,
			CoursingOrder("xxZxZ")->0,
			CoursingOrder("xxZZx")->4,
			CoursingOrder("xxxZZ")->(6+6)
		), In() -> Map(
			CoursingOrder("ZZxxx")->(14+6),
			CoursingOrder("ZxZxx")->2,
			CoursingOrder("ZxxZx")->6,
			CoursingOrder("ZxxxZ")->(16+6),
			CoursingOrder("xZZxx")->4,
			CoursingOrder("xZxZx")->0,
			CoursingOrder("xZxxZ")->6,
			CoursingOrder("xxZxZ")->2,
			CoursingOrder("xxZZx")->4,
			CoursingOrder("xxxZZ")->(14+6)
		), Fifths() -> Map(
			CoursingOrder("ZZxxx")->(6+6),
			CoursingOrder("ZxZxx")->0,
			CoursingOrder("ZxxZx")->4,
			CoursingOrder("ZxxxZ")->(7+6),
			CoursingOrder("xZZxx")->4,
			CoursingOrder("xZxZx")->0,
			CoursingOrder("xZxxZ")->2,
			CoursingOrder("xxZxZ")->2,
			CoursingOrder("xxZZx")->0,
			CoursingOrder("xxxZZ")->(7+6)
		))
	val goodNegativeCO = Set(CoursingOrder("ZZxxx"),CoursingOrder("ZxxxZ"),CoursingOrder("xxxZZ"))

	val maxCourses = 6
	val minScore = 150
	val minEssent = 2
	val singles = true

	/** This one allows coursing orders to be revisited, as long as it's in a different course section
	 *  (set up for PB, may be too restrictive for spliced). */
	def searchMultiVisit(current: CoursingOrder, found: Map[CallType,Set[CoursingOrder]],
											 lastCall: CallType, revComp: List[String],
											 music: Int, nCourses: Int, nEssential: Int, nSingles: Int)
	{
		def output(calls: List[String])
		{
			val pe = actualPartEnd(CoursingOrder("53246"), calls)
			if (pe.raw.startsWith("6"))
				println("" + music + "/" + nEssential + "/" + (nCourses + 1) + " " + comp(CoursingOrder("53246"), calls))
		}

		def musicFor(co: CoursingOrder, callPos: CallType, nSing: Int): Int =
			if (nSing%2==0 || goodNegativeCO(co))
				segmentMusic(callPos)(co)
			else
				0

		def search(newCO: CoursingOrder, nextCallPos: CallType, revCalls: List[String], nEssent: Int, nSing: Int): Unit =
		{
			val home = nextCallPos==Out()
			if (home && newCO==Start && nCourses+1==maxCourses)
			{
				if (music>=minScore && revCalls.head.equals(revComp.last)
						&& nEssential>=minEssent && (nSingles%2)==0 && nSingles<4)
					output(revComp.reverse)
			}
			else if (nCourses<maxCourses)
			{
				//val segment = disjointSegments(nextCallPos)
				val segment = nextCallPos
				val foundAtThisPos = found.getOrElse(segment, Set())
				if (!foundAtThisPos(newCO))
				{
					val newNCourses = nCourses + (if (home) 1 else 0)
					val newFound = found + (segment -> (foundAtThisPos + newCO))
					val newMusic = music + musicFor(newCO, nextCallPos, nSing)
					searchMultiVisit(newCO, newFound, nextCallPos, revCalls, newMusic, newNCourses, nEssent, nSing)
				}
			}
		}
		val nextCallPos = courseSegmentOrder(lastCall)
		val essentialPlain = current==CoursingOrder("ZZxxx") && nextCallPos==Fifths() || current==CoursingOrder("xxxZZ") && nextCallPos==In()
		search(current, nextCallPos, revComp, nEssential+(if (essentialPlain) 1 else 0), nSingles)
		if (!essentialPlain)
		{
			search(nextCallPos.permute(current), nextCallPos, nextCallPos.name::revComp, nEssential, nSingles)
			if (singles)
				search(nextCallPos.permuteSingle(current), nextCallPos, (nextCallPos.name+"'")::revComp, nEssential, nSingles+1)
		}
	}

	def actualPartEnd(from: CoursingOrder, calls: List[String]): CoursingOrder = calls match {
		case Nil => from
		case call::rest => {
			val callType = callMap(call.head)
			val to = if (call.contains('\'')) callType.permuteSingle(from) else callType.permute(from)
			actualPartEnd(to, rest)
		}
	}

	def comp(from: CoursingOrder, calls: List[String]): String = calls match {
		case Nil => from.toString
		case call::rest => {
			val callType = callMap(call.head)
			val to = if (call.contains('\'')) callType.permuteSingle(from) else callType.permute(from)
			from+" "+call+" "+comp(to, rest)
		}
	}


}