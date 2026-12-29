package net.snowtiger.spliced.composition

import net.snowtiger.ringing.NamedMethod
import net.snowtiger.spliced.tables.{Node, Tables}

import scala.annotation.tailrec

/**
 * Adjusts its totals when a node is replaced, instead of adding them up again from all the nodes.
 *
 * @author mark
 */

case class ImmutableFalseTrackerComposition(override val falseScore: Int, nodes1: List[Node], workCount: WorkCount, music1: MusicCount, length1: Int, tables1: Tables)
		extends ImmutableCompositionBase(nodes1, tables1)
{
	override def makeNew(nodes: List[Node], tables: Tables) =
		Composition(nodes, tables)

	override lazy val length = length1

	override lazy val music = music1

	override lazy val methodsUsed: Set[NamedMethod] = workCount.methodsUsed

	override def methodCounts(methods: List[NamedMethod]) = methods.map(workCount.nLeads(_))

	override def atwScore = workCount.atwScore

	override def isAtw = workCount.isAtw

	override def balanceString = super.balanceString

	override def replaceNode(i: Int, newNode: Node) =
	{
		val (pre, post) = nodes.splitAt(i)
		val oldNode = post.head
		val postTail = post.tail
		val newFalse = falseScoreChange(oldNode, newNode, pre, 0) + falseScoreChange(oldNode, newNode, postTail, 0)
		ImmutableFalseTrackerComposition(
			falseScore + newFalse,
			pre++(newNode::postTail),
			workCount.replace(tables.workIn(oldNode), tables.workIn(newNode)),
			music + newNode.music - oldNode.music,
			length + (newNode.length-oldNode.length)*tables.compPlan.nparts,
			tables)
	}

	@tailrec
	private def falseScoreChange(oldNode: Node, newNode: Node, others: List[Node], change: Int): Int =
		if (others.isEmpty)
			change
		else
			falseScoreChange(oldNode, newNode, others.tail, change + doubleFalseScore(newNode, others.head) - doubleFalseScore(oldNode, others.head))

	private def doubleFalseScore(node: Node, other: Node): Int =
		Composition.falseScore(node, other) + Composition.falseScore(other, node)
}
