package net.snowtiger.spliced.atw.anneal

import net.snowtiger.ringing.{PN, Row}
import net.snowtiger.spliced.atw.construct.CompMusic

/**
 * A plan with its methods filled in, each given as the place notation of half a lead including the half lead change.
 * Everything here is worked out by ringing the composition in full, so it proves what the search tables claim.
 *
 * @author mark
 */
case class AtwComposition(plan: AtwPlan, methods: Map[Char,List[PN]])
{
	import AtwPlan.{courseLead, nbells, piecesOfWork}

	private def lead(letter: Char) = methods(letter)++methods(letter).reverse.tail

	private val leadsRung =
	{
		var lh = Row(nbells)
		plan.leads.map{(l)=>
			val rows = (lead(l.letter):+plan.callPN(l)).scanLeft(lh)((r,pn)=> r.apply(pn))
			lh = rows.last
			(l.letter, rows.init)
		}
	}

	val rows: Vector[Row] = leadsRung.flatMap(_._2)
	val comesRound = rows.last.apply(plan.callPN(plan.leads.last)).isRounds
	val isTrue = rows.distinct.size==rows.size
	val isAllTheWork = piecesOfWork(leadsRung.map(p=> (p._1, p._2.head)))==methods.size*49
	/** The number of different paths taken by a working bell from lead head to lead end; seven for each method if every lead is different. */
	val differentLeads = methods.keys.toSeq.flatMap{(m)=>
		val firstLead = lead(m).scanLeft(Row(nbells))((r,pn)=> r.apply(pn))
		(2 to nbells).map(bell=> firstLead.map(_.placeOf(bell)))
	}.distinct.size

	def isProved = comesRound && isTrue && isAllTheWork && differentLeads==methods.size*7

	/** The music from each course head the composition could start from, given as the number of the lead. */
	lazy val musicByStart: Map[Int,CompMusic] =
		plan.leadHeads.zipWithIndex.collect{ case (lh, i) if courseLead(lh).exists(_._2==0) =>
			val fromHere = lh.toPerm.inverse
			i -> rows.map(CompMusic(fromHere, _)).reduce(_+_)
		}.toMap

	lazy val (bestStart, music) = musicByStart.maxBy(p=> (p._2.total, p._2.r5678))

	/** The methods in alphabetical order of their letters, as read by the companion object. */
	def halfLeads = plan.letters.map(l=> PN.output(methods(l))).mkString(" ")

	/** The calling by course from the most musical start, then the methods. */
	override def toString =
	{
		val fromHere = plan.leadHeads(bestStart).toPerm.inverse
		val leads = plan.leads.zip(plan.leadHeads)
		val rotated = leads.drop(bestStart)++leads.take(bestStart)
		val courses = rotated.foldLeft(List[(String,String)]()){(revCourses, p)=>
			val co = courseLead(p._2.permuteBy(fromHere)).get._1.raw
			val rung = p._1.letter.toString+p._1.call.toString.trim
			revCourses match
			{
				case (`co`, leads)::rest => (co, leads+rung)::rest
				case _ => (co, rung)::revCourses
			}
		}.reverse
		rows.size+" changes, "+plan.changesOfMethod+" changes of method, "+plan.nBobs+" bobs, "+plan.nSingles+" singles, music "+music+", "+
				differentLeads+" different leads"+(if (isProved) "" else " *** NOT PROVED ***")+"\n\n"+
				courses.map(c=> c._1+"  "+c._2).mkString("\n")+"\n\n"+
				plan.letters.map(l=> l+" "+plan.lhGroups(l)+" "+PN.output(methods(l))).mkString("\n")
	}
}

object AtwComposition
{
	/** Methods are given in alphabetical order of their letters in the plan. */
	def apply(plan: AtwPlan, halfLeads: String): AtwComposition =
		AtwComposition(plan, plan.letters.zip(halfLeads.split(' ').map(PN.parseToList(_, AtwPlan.nbells))).toMap)
}
