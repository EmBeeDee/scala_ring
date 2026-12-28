package net.snowtiger.spliced.atw3part

import net.snowtiger.spliced.atw3part.Constants._

import scala.collection.BitSet

/**
 * @author mark
 */

case class NodeBuilder(start: Row3, revLeads: List[Lead], atw: BitSet, falseLeads: BitSet, music: Int)
{
	def this(lead: Lead) = this(lead.lh, List(lead), lead.atw, lead.falseSet, lead.music)

	lazy val coursingOrder = start.three.map(_.coursingOrder(PB_PERM))

	def isNegative = !start.pick.positive
	def isCompleteCourse = revLeads.size==NBELLS-1
	def isRoundBlock = nextPlainLH==start
	def isAtCall = lastLead.bobsTo.nonEmpty
	def hasRounds = revLeads.exists(_.lh.isRounds)
	def containsLH(lh: Row3) = revLeads.exists(_.lh==lh)

	def lastLead = revLeads.head
	def lastMethod = lastLead.method
	def nextPlainLH = lastLead.plain

	/** Return None if the new lead is false against any existing. No need to check
	 *  ATW is extended fully, because this will always be the case within a course. */
	def add(lead: Lead): Option[NodeBuilder] = {
		if (falseLeads(lead.n)) None
		else Some(
			NodeBuilder(start, lead::revLeads, atw++lead.atw, falseLeads++lead.falseSet, music+lead.music))
	}
}