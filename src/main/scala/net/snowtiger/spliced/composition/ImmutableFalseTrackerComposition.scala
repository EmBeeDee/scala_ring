package net.snowtiger.spliced.composition

import net.snowtiger.ringing.NamedMethod
import net.snowtiger.spliced.tables.{Node, Tables}

/**
 * Adjusts its totals when a node is replaced, instead of adding them up again from all the nodes.
 *
 * @param makeNodes only called if the nodes are needed, which they aren't for most of the compositions tried by a search
 * @param findLongestRun only called if the longest run is needed, which depends on the score function
 * @author mark
 */

class ImmutableFalseTrackerComposition(override val falseScore: Int, makeNodes: () => List[Node], workCount: WorkCount, music1: MusicCount, length1: Int,
                                       findLongestRun: () => Int, tables1: Tables)
		extends ImmutableCompositionBase(tables1)
{
	override lazy val nodes = makeNodes()

	override def makeNew(nodes: List[Node], tables: Tables) =
		Composition(nodes, tables)

	override lazy val length = length1

	override lazy val music = music1

	override lazy val longestNoComRun = findLongestRun()

	override lazy val methodsUsed: Set[NamedMethod] = workCount.methodsUsed

	override def methodCounts(methods: List[NamedMethod]) = methods.map(workCount.nLeads(_))

	override def leadsPerMethodUsed = workCount.leadsPerMethodUsed

	override def atwScore = workCount.atwScore

	override def isAtw = workCount.isAtw

	override def balanceString = super.balanceString

	private lazy val nodeArray = nodes.toArray
	/** Only needed once a search tries to change this composition, which it never does for most of those it makes */
	private lazy val falseTotals = new FalseTotals(nodeArray, tables.falseLeadNumbers)

	private lazy val methodRuns = new MethodRuns(nodeArray, compPlan.nparts)

	override def getNodeAt(i: Int) = nodeArray(i)

	override def replaceNode(i: Int, newNode: Node) =
	{
		val oldNode = nodeArray(i)
		// Kept separately so that the new composition holds on to these nodes, but not to the whole of this composition
		val currentNodes = nodes
		val currentRuns = methodRuns
		new ImmutableFalseTrackerComposition(
			falseScore + falseAgainstOthers(newNode, i) - falseAgainstOthers(oldNode, i),
			() => currentNodes.updated(i, newNode),
			workCount.replace(tables.workIn(oldNode), tables.workIn(newNode)),
			music + newNode.music - oldNode.music,
			length + (newNode.length-oldNode.length)*tables.compPlan.nparts,
			() => currentRuns.longestWith(newNode, i),
			tables)
	}

	/** The part of the falseScore which would be due to the given node, if it were at position i */
	private def falseAgainstOthers(node: Node, i: Int): Int =
		falseTotals.falseAgainstOthers(node, i) + node.internallyFalse*(nodeArray.length-1)
}
