package net.snowtiger.spliced.atw

import net.snowtiger.spliced.atw.LinkedComposition._
import net.snowtiger.spliced.atw.NewAtwGroupFinder.{CourseSet, nbells}
import net.snowtiger.spliced.search.coursingorder.CoursingOrder

import java.io.PrintStream

/**
 * @author mark
 */

case class NewCourseSetComp(methods: List[CourseSet], cosPerTenorPos: List[Set[CoursingOrder]], uniqueCOs: Set[CoursingOrder])
{

	def tryAdd(cs: CourseSet): Option[NewCourseSetComp] =
	{
		if (cs.cos.zip(cosPerTenorPos).forall(p => !p._2(p._1)))
			Some(doAdd(cs))
		else None
	}

	/** Must have checked for truth first! */
	def doAdd(cs: CourseSet): NewCourseSetComp =
		NewCourseSetComp(cs :: methods, cosPerTenorPos.zip(cs.cos).map(p => p._1 + p._2), uniqueCOs ++ cs.uniqueCos)

	def suitabilityScore: Double = methods.size.toDouble / uniqueCOs.size

	lazy val coFrequency: Map[CoursingOrder, Int] =
		methods.flatMap(_.cos).groupBy(identity).view.mapValues(_.size).toMap

	/** Sorted by frequency, least popular CO first */
	lazy val cosByFrequency: List[(Int,Set[CoursingOrder])] =
		coFrequency.keySet.groupBy(coFrequency).toList.sortBy(_._1)

	def smallestCoIncidence =
		cosByFrequency.head._1

	def output(out: PrintStream): Unit =
	{
		val cosBySize = cosByFrequency.map(p=> (p._1,p._2.mkString(",")))
		out.println(methods.size + " methods, " + uniqueCOs.size + " cos: " + cosBySize.mkString(" "))
		methods.reverse.zipWithIndex.foreach((p) => out.println("" + (p._2 + 1) + " " + p._1.cos.mkString(", ")))
		out.println()
	}

	// -----------------------------------------------------------------------
	// --------------------- Linking -----------------------------------------
	// -----------------------------------------------------------------------

	def byCallingPos(cos: List[List[CoursingOrder]]): List[List[CoursingOrder]] =
	{
		if (cos.head.isEmpty) Nil
		else cos.map(_.head) :: byCallingPos(cos.map(_.tail))
	}

	lazy val cosByCallingPos = byCallingPos(methods.map(_.cos))

	def findCO(co: CoursingOrder, xs: List[CoursingOrder], leadNum: Int): Option[(Int, Char)] =
		xs.indexOf(co) match
		{
			case i if i < 0 => None
			case methodN if methodN >= 0 => Some(leadNum, ('A' + methodN).toChar)
		}

	def methodAndLeadsForCO(co: CoursingOrder): Map[Int, Char] =
		cosByCallingPos.zipWithIndex.flatMap(p => findCO(co, p._1, p._2)).toMap

	lazy val linkedCos: List[LinkedCoursingOrder] = formLinks()

	def formLinks(): List[LinkedCoursingOrder] = {
		var cos = uniqueCOs.map(co => LinkedCoursingOrder(co, methodAndLeadsForCO(co))).toList.sortBy(_.nLeads)

		def formInboundLinks() = {
			var linking = true
			while (linking) {
				cos.foreach(_.populateInboundLinks(cos.toSet))
				val (linked, unlinkable) = cos.partition(_.inboundLinks.nonEmpty)
				cos = linked
				if (unlinkable.isEmpty) linking = false
			}
		}

		def formOutboundLinks(): Unit =	{
			cos.foreach(_.populateOutboundLinks(cos))
		}

		formInboundLinks()
		formOutboundLinks()
		cos
	}

	def isLinked = linkedCos.size == uniqueCOs.size && linkedCos.forall(_.outboundLinks.nonEmpty)

	def findCompositions(): List[LinkedComposition] =
	{
		var hiwater = 0

		def search(revComp: List[(String, LinkedCoursingOrder)], seen: Map[CoursingOrder, Set[String]]): List[LinkedComposition] =
		{
			val last = revComp.head
			var results = List[LinkedComposition]()
			for ((call, nextCo) <- last._2.outboundLinks)
			{
				if (nextCo.co == CoursingOrder.Start)
				{
					if (seen.size > hiwater)
						hiwater = seen.size
					if (linkedCos.size == seen.size)
						results = LinkedComposition(((call, nextCo) :: revComp).reverse.map(p => (p._1, p._2.co))) :: results
				}
				val seenForCo = seen.getOrElse(nextCo.co, Set())
				if (!seenForCo(call))
				{
					val newSeen = seen + (nextCo.co -> (seenForCo + call))
					results ++= search((call, nextCo) :: revComp, newSeen)
				}
			}
			results
		}

		val comps = if (isLinked)
			search(List((Home, linkedCos.find(_.co == CoursingOrder.Start).get)), Map(CoursingOrder.Start -> Set(Home)))
		else
			Nil
		//println("Comp search hiwater "+hiwater)
		comps
	}

	def findSplicesFor(comp: Option[LinkedComposition]): List[Map[Char, LHGroup]] =
	{

		def combine3(splice1: Map[Char, LHGroup], splice2: Map[Char, LHGroup]): Option[Map[Char, LHGroup]] =
		{
			val (collide, diff) = splice2.partition(p => splice1.contains(p._1))
			if (collide.forall(p => splice1(p._1) == p._2))
				Some(splice1 ++ diff)
			else
				None
		}

		def combine2(splices1: List[Map[Char, LHGroup]], splices2: List[Map[Char, LHGroup]]): List[Map[Char, LHGroup]] =
			splices1.flatMap(s1 => splices2.flatMap(s2 => combine3(s1, s2)))

		def combine1(splices: List[Map[Char, LHGroup]], remaining: List[List[Map[Char, LHGroup]]]): List[Map[Char, LHGroup]] =
		{
			if (splices.isEmpty || remaining.isEmpty) splices
			else combine1(combine2(splices, remaining.head), remaining.tail)
		}

		val splices = comp match {
			case None => linkedCos.map(_.findFullCourseSplices())
			case Some(c) => linkedCos.map(_.findSplicesFor(c))
		}
		combine1(splices.head, splices.tail)
	}

	def printIfHasCompositions() =
	{
		val comps = findCompositions()
		if (comps.nonEmpty)
		{
			println()

			def printSplices(splices: List[Map[Char, LHGroup]]): String =
			{
				if (splices.isEmpty) ""
				else "SPLICES: " + splices.map(_.toList.mkString(",")).mkString(" ")
			}

			linkedCos.foreach(println(_))
			println(printSplices(findSplicesFor(None)))
			comps.foreach(c => println(c + " " + printSplices(findSplicesFor(Some(c)))))
			methods.zipWithIndex.foreach((p) => println(('A' + p._2).toChar + " " + p._1))
			println()
		}
		//else
			//print(".")
	}

}

case class LinkedCoursingOrder(co: CoursingOrder, leadsAndMethods: Map[Int, Char])
{
	val nLeads = leadsAndMethods.size
	var inboundLinks = Map[String, LinkedCoursingOrder]()
	var outboundLinks = Map[String, LinkedCoursingOrder]()

	def findFullCourseSplices(): List[Map[Char, LHGroup]] =
		leadsAndMethods.keySet.filter(l=> Set(0,1,nbells-2)(l)).toList match {
			case Nil => Nil
			case lead::others => findSplices(List((lead,lead)))
		}

	def findSplicesFor(lc: LinkedComposition): List[Map[Char, LHGroup]] =
	{
		val entriesAndExits: List[(Int, Int)] = lc.entryExits.filter(_._2 == co).map(ee => (ee._1, ee._3))
		findSplices(entriesAndExits)
	}

	def findSplices(entriesAndExits: List[(Int, Int)]): List[Map[Char, LHGroup]] =
	{
		var splices = List[Map[Char, LHGroup]]()

		def search3(lead: Int, method: Char, lhg: LHGroup, exit: Int, assignments: Map[Char, LHGroup],
								leadsLeft: Map[Int, Char], handstrokesUsed: Set[Int], subcoursesLeft: List[(Int, Int)]): Unit =
		{
			val (nextHandstrokeLH, nextPlainBackLH, nextCallBackLH) = lhg.from(lead)
			if (!handstrokesUsed(nextHandstrokeLH)) {
				val newHandstrokesUsed = handstrokesUsed+nextHandstrokeLH
				if (nextCallBackLH.filter(_==exit).isDefined)
					search1(assignments, leadsLeft, newHandstrokesUsed, subcoursesLeft)
				else leadsLeft.get(nextPlainBackLH) match
				{
					case None =>
					case Some(nextMethod) => 
						search2(nextPlainBackLH, nextMethod, exit, assignments, leadsLeft-nextPlainBackLH, newHandstrokesUsed, subcoursesLeft)
				}
			}
		}

		def search2(lead: Int, method: Char, exit: Int, assignments: Map[Char, LHGroup], leadsLeft: Map[Int, Char],
								handstrokesUsed: Set[Int], subcoursesLeft: List[(Int, Int)]): Unit =
		{
			assignments.get(method) match
			{
				case None =>
				{
					for (lhg <- allLHGroups.values)
						search3(lead, method, lhg, exit, assignments+(method->lhg), leadsLeft, handstrokesUsed, subcoursesLeft)
				}
				case Some(lhg) => search3(lead, method, lhg, exit, assignments, leadsLeft, handstrokesUsed, subcoursesLeft)
			}
		}

		def search1(assignments: Map[Char, LHGroup], leadsLeft: Map[Int, Char], handstrokesUsed: Set[Int],
								subcoursesLeft: List[(Int, Int)]): Unit =
		{
			if (subcoursesLeft.isEmpty)
			{
				if (leadsLeft.isEmpty)
					splices = assignments :: splices
			}
			else
			{
				val (entry, exit) = subcoursesLeft.head
				leadsLeft.get(entry) match
				{
					case None =>
					case Some(method) =>
						search2(entry, method, exit, assignments, leadsLeft - entry, handstrokesUsed, subcoursesLeft.tail)
				}
			}
		}

		search1(Map(), leadsAndMethods, Set(), entriesAndExits)
		splices
	}

	def populateInboundLinks(cos: Set[LinkedCoursingOrder]): Unit =
	{
		def addLink(call: String) =
		{
			val parentCo = co.permBy(InboundCallPerms(call))
			cos.find(_.co == parentCo).foreach(parentLink => inboundLinks += call -> parentLink)
		}

		inboundLinks = Map()
		AllowedInboundCalls.foreach(call => leadsAndMethods.find(_._1 == call._1).foreach(p => addLink(call._2)))
	}

	def populateOutboundLinks(cos: List[LinkedCoursingOrder]): Unit =
	{
		val matchingInbound = cos.map(lco => (lco, lco.inboundLinks.toList.filter(_._2.co == co).map(_._1))).filter(_._2.nonEmpty)
		outboundLinks = matchingInbound.map(p => (p._2.head, p._1)).toMap
	}

	def printInboundLinks: String =
	{
		if (inboundLinks.isEmpty) "NOLINK"
		else inboundLinks.map(p => (p._1, p._2.co)).mkString(" ")
	}

	def printOutboundLinks: String =
	{
		if (outboundLinks.isEmpty) "NOLINK"
		else outboundLinks.map(p => (p._1, p._2.co)).mkString(" ")
	}

	override def toString: String = co + " -> " + leadsAndMethods.toList.mkString(" ") + " " + printOutboundLinks
}

case class LinkedComposition(comp: List[(String, CoursingOrder)])
{
	lazy val allCos = comp.map(_._2).toSet

	lazy val entryExits: List[(Int, CoursingOrder, Int)] =
		comp.sliding(2).toList.map(xs => (CallingPositions(xs.head._1), xs.head._2, CallingPositions(xs.tail.head._1)))

	override def toString: String = "comp: " + comp.mkString(" ")
}

case class LHGroup(lhg: Char, hlhDelta: Int, blhDelta: Int) {
	private def applyDelta(i: Int, d: Int) = (i+d)%(nbells-1)
	def from(lh: Int) = {
		val handstrokeLH = applyDelta(lh ,hlhDelta)
		val plainBackstrokeLH = applyDelta(lh, blhDelta)
		val callBackstrokeLH = fourthsPlaceTenorsTogetherCalls.get(handstrokeLH)
		(handstrokeLH, plainBackstrokeLH, callBackstrokeLH)
	}

	override def toString: String = lhg.toString
}

object LinkedComposition {
	val Home = "H"
	val Wrong = "W"
	val Middle = "M"
	val Before = "B"
	val Single = "s"
	val AllowedInboundCalls = Map(0 -> Home, 1 -> Wrong, (nbells - 2) -> Middle)
	val CallingPositions = Map(Home -> 0, Wrong -> 1, Middle -> (nbells - 2), Before -> (nbells / 2 - 1))
	val lhGroups2ndsPlace = Map('a'->LHGroup('a',1,1), 'b'->LHGroup('b',2,2), 'c'->LHGroup('c',3,3),
		'd'->LHGroup('d',4,4), 'e'->LHGroup('e',5,5), 'f'->LHGroup('f',6,6))
	val lhGroupsNthsPlace = Map('g'->LHGroup('g',2,1), 'h'->LHGroup('h',3,2), 'j'->LHGroup('j',4,3),
		'k'->LHGroup('k',5,4), 'l'->LHGroup('l',6,5), 'm'->LHGroup('m',0,6))
	val allLHGroups = lhGroups2ndsPlace++lhGroupsNthsPlace
	val fourthsPlaceTenorsTogetherCalls = Map(0->0, 1->1, 4->3, 6->6)

	private def s(call: String) = Single+call

	val InboundCallPerms = Map(Home -> CoursingOrder("54326").asPlacesPerm, Wrong -> CoursingOrder("25346").asPlacesPerm,
		Middle -> CoursingOrder("53624").asPlacesPerm, Before -> CoursingOrder("32465").asPlacesPerm,
		s(Home) -> CoursingOrder("54236").asPlacesPerm, s(Wrong) -> CoursingOrder("23546").asPlacesPerm,
		s(Middle) -> CoursingOrder("53642").asPlacesPerm)
	val OutboundCallPerms = Map(Home -> CoursingOrder("52436").asPlacesPerm, Wrong -> CoursingOrder("32546").asPlacesPerm,
		Middle -> CoursingOrder("53462").asPlacesPerm, Before -> CoursingOrder("65324").asPlacesPerm,
		s(Home) -> CoursingOrder("54236").asPlacesPerm, s(Wrong) -> CoursingOrder("23546").asPlacesPerm,
		s(Middle) -> CoursingOrder("53642").asPlacesPerm)

	def apply(comp: String): LinkedComposition = {
		var co = CoursingOrder.Start
		var lc = List((Home,co))
		var single = false
		for (c <- comp) {
			if (c=='s')
				single = true
			else if ((Home+Wrong+Middle+Before).contains(c)) {
				val call = (if (single) Single else "")+c
				co = co.permBy(OutboundCallPerms(call))
				lc = (call,co)::lc
				single = false
			}
			else
				single = false
		}
		LinkedComposition(lc.reverse)
	}
}

