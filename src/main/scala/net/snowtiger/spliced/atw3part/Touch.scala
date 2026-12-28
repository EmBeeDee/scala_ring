package net.snowtiger.spliced.atw3part

import scala.collection.BitSet

/**
 * @author mark
 */

case class Touch(start: Row3, revNodes: List[Node], atw: BitSet, leads: BitSet, length: Int, music: Int, tables: Tables)
{
	def this(node: Node, tables: Tables) = this(node.start, List(node), node.atw, node.leads, node.length, node.music, tables)
	def this(start: Row3, tables: Tables) = this(start, Nil, BitSet(), BitSet(), 0, 0, tables)

	def next = revNodes.head.bobsTo
	def completeAtw = atw.size==tables.CURRENT_ATW_TARGET

	def extend(node: Node): Option[Touch] = {
		val newLen = length+node.length
		val newAtw = atw++node.atw
		val requiredAtwSize = (newLen*tables.REQUIRED_ATW_PER_LEAD).toInt
		if (newAtw.size < requiredAtwSize) None
		else if (!leads.intersect(node.falseLeads).isEmpty) None
		else Some(Touch(start, node::revNodes, newAtw, leads++node.leads, newLen, music+node.music, tables))
	}

	def extend2(node: Node, newStart: Row3): Touch = {
		Touch(newStart, node::revNodes, atw++node.atw, leads++node.leads, length+node.length, music+node.music, tables)
	}

	def nodesLeft: Set[Node] = {
		val trueNodesLeft = tables.nodeMap.values.flatten.filter(_.falseLeads.intersect(leads).isEmpty)
		val diffAtw = trueNodesLeft.filter(_.atw.intersect(atw).isEmpty)
		diffAtw.toSet
	}

	override def toString: String = {
		val nodes = revNodes.reverse
		length+" m="+music+" "+atwString+" "+nodes.head.start.pick+" "+ nodes.map(_.shortString).mkString(" ")+
				" "+revNodes.head.bobsTo.pick
	}

	def atwString: String = tables.atwString(atw)
}