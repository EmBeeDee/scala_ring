package net.snowtiger.spliced.atw.anneal

import net.snowtiger.ringing.{PN, Row}
import net.snowtiger.spliced.atw.MethodCourse
import net.snowtiger.spliced.atw.construct.MethodLeads
import net.snowtiger.spliced.composition.Stage
import net.snowtiger.spliced.search.coursingorder.CoursingOrder

/** One lead of a plan: the letter of the method, and the call at the end of the lead. */
case class PlanLead(letter: Char, call: Char)

/**
 * The calling of a one-part all-the-work composition and the lead head group of each method, but not the methods.
 * It is written as each letter with its lead head group, then the leads in order with "-" for a bob and "s" for a single.
 *
 * @author mark
 */
case class AtwPlan(lhGroups: Map[Char,String], leads: Vector[PlanLead])
{
	import AtwPlan._

	val letters = lhGroups.keys.toVector.sorted

	private val leadHeadsRung = leads.scanLeft(Row(nbells))((lh, lead)=> call(leadEnd(lh, lead), lead))
	val leadHeads = leadHeadsRung.init
	val comesRound = leadHeadsRung.last.isRounds

	val nBobs = leads.count(_.call==Bob)
	val nSingles = leads.count(_.call==Single)
	/** Changes of method from lead to lead, not counting any from the last lead back to the first. */
	val changesOfMethod = leads.zip(leads.tail).count(p=> p._1.letter!=p._2.letter)

	private def leadEnd(leadHead: Row, lead: PlanLead) = leadHead.apply(MethodLeads.lePerms(lhGroups(lead.letter)))

	private def call(leadEnd: Row, lead: PlanLead) = leadEnd.apply(callPN(lead))

	/** The change rung at the end of the lead, whether or not there is a call. */
	def callPN(lead: PlanLead): PN = lead.call match
	{
		case Bob => BobPN
		case Single => SinglePN
		case _ => if (lhGroups(lead.letter).head<'g') MethodLeads.pn12 else MethodLeads.pn18
	}

	/** Whether the plan is a true round block, as far as the lead heads and lead ends can show, with every bell ringing all the work. */
	def isComplete =
	{
		val leadEnds = leadHeads.zip(leads).map(p=> leadEnd(p._1, p._2))
		comesRound && (leadHeads++leadEnds).distinct.size==2*leads.size && piecesOfWork(leads.map(_.letter).zip(leadHeads))==letters.size*49
	}

	/** One entry for each letter in alphabetical order, in the form used to build tables of methods. */
	lazy val methodLeads: List[MethodLeads] =
	{
		val rung = leads.zip(leadHeads).groupBy(_._1.letter)
		letters.zipWithIndex.map{(p)=>
			val cos = rung(p._1).map(lead=> courseLead(lead._2).get).sortBy(_._2)
			assert(cos.map(_._2)==(0 until nbells-1), "Method "+p._1+" does not ring all the work")
			MethodLeads(MethodCourse(nbells, p._2, 0, cos.map(_._1).toList), lhGroups(p._1))
		}.toList
	}

	def description = leads.size+" leads, "+letters.size+" methods in groups "+lhGroups.values.toSeq.sorted.mkString+", "+
			changesOfMethod+" changes of method, "+nBobs+" bobs, "+nSingles+" singles"

	override def toString = letters.map(l=> l+lhGroups(l)).mkString+" "+
			leads.map(lead=> if (lead.call==Plain) lead.letter.toString else lead.letter.toString+lead.call).mkString
}

object AtwPlan
{
	val nbells = 8
	val Plain = ' '
	val Bob = '-'
	val Single = 's'
	val BobPN = PN("14")
	val SinglePN = PN("1234")

	def apply(plan: String): AtwPlan =
	{
		val Array(groups, leads) = plan.split(' ')
		AtwPlan("(.)(.)".r.findAllMatchIn(groups).map(m=> m.group(1).head -> m.group(2)).toMap,
			"([A-Z])([-s]?)".r.findAllMatchIn(leads).map(m=> PlanLead(m.group(1).head, m.group(2).headOption.getOrElse(Plain))).toVector)
	}

	/** The plan of Mythical Beasts, as rung, which is splice l1 of the original search. */
	val MythicalBeasts = AtwPlan("AcBcCbDeEaFbGdHfIbKfLfMbNeOdPaRfSbTaUgVfWfYaZb "+
			"V-VA-HGLIT-GLITCH-TCHGLI-C-UN-ITCHG-TCHGLI-CHG-OWZYFsDEBUNKsR-Y-BUNKD-KDEBUN-UNKDEB-E-MPSVA-FROWZ-LIT-L-"+
			"ZYFRO-EBUNKD-FROWZY-W-KDEB-MPS-SVAMP-AMPS-WZ-ZYF-FROWZY-HGLITC-ROW-BUNKDE-YFRO-P-AMPSV-PSVAM-SVAM-")

	/** A plan from WholeCoursePlanFinder which is known to give complete compositions. */
	val WholeCourses = AtwPlan("AeBdCeDaEeFcGeHeIeJaKdLaMdNbOcPfQfRfSbTbUfVcWc "+
			"KNPOsHAIGEGEsLJMsHCIsKN-MKsG-BAFGCGD-QWSUTVR-CHDBsNPOLJMKsIFsNPOLJ-LsIDBEFHCsJMKNPO-PsGCAD-AFHCIDB-W"+
			"SsNPOLJMKsUTVRQ-BAFsOLJMsDB-VRQWSUT-RQW-TVRQWSU-UT-RQWSUTV-CIDBEsJMKNPOsHAIAEGEsLsFH-VRQWS-SUTV-EFs")

	private val courseLeads = Stage(nbells).LeadheadsByNumber.zipWithIndex.map{(p)=> (p._1.placeOf(7), p._1.placeOf(8)) -> (p._1.toPerm.inverse, p._2)}.toMap

	/** The coursing order and lead number of a lead head, or None if the tenors are parted. */
	def courseLead(leadHead: Row): Option[(CoursingOrder,Int)] = courseLeads.get(leadHead.placeOf(7), leadHead.placeOf(8)).map{(p)=>
		(CoursingOrder(leadHead.apply(p._1).coursingOrder()), p._2)}

	/** The number of different combinations of method, bell and place bell; 49 for each method makes the composition all the work. */
	def piecesOfWork(leads: Seq[(Char,Row)]) =
		leads.flatMap(p=> (2 to nbells).map(place=> (p._1, p._2.bellAt(place), place))).distinct.size
}
