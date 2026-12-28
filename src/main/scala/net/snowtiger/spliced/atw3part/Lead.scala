package net.snowtiger.spliced.atw3part

import net.snowtiger.ringing.NamedMethod

import scala.collection.BitSet

/**
 * @author mark
 */
case class Lead(n: Int, method: NamedMethod, lh: Row3, atw: BitSet, rows: BitSet, plain: Row3, bobsTo: Option[Row3], music: Int) {
	var falseSet:BitSet = BitSet()

	def populate(allLeads: Set[Lead]) = {
		val falseleads = allLeads.filter(falseWith).map(_.n)
		falseSet++= falseleads
	}

	def falseWith(other: Lead): Boolean = !other.rows.intersect(this.rows).isEmpty
}
