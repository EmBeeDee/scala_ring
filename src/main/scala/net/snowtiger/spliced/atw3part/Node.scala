package net.snowtiger.spliced.atw3part

import net.snowtiger.ringing.NamedMethod

import scala.collection.BitSet

/**
 * @author mark
 */
class Node(val nb: NodeBuilder, val start: Row3, val bobsTo: Row3, val hasRounds: Boolean, val methods: List[NamedMethod], val atw: BitSet, val leads: BitSet, val falseLeads: BitSet, val music: Int) {
	def this(nb: NodeBuilder) =
		this(nb, nb.revLeads.last.lh, nb.lastLead.bobsTo.getOrElse(null), nb.hasRounds,
			nb.revLeads.map(_.method).reverse, nb.atw, BitSet()++nb.revLeads.map(_.n), nb.falseLeads,
			nb.music)

	val length = methods.size

	def goodWith(other: Node) =
		atw.intersect(other.atw).isEmpty && leads.intersect(other.falseLeads).isEmpty

	override def toString: String = start.pick+" "+shortString

	def callingPos = if (bobsTo==null) "-" else bobsTo.callingPosition

	def shortString: String =
		methods.map(_.abbrev).mkString+"("+callingPos+")"
}
