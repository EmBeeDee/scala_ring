package net.snowtiger.spliced.composition

import net.snowtiger.spliced.tables.Node

/**
 * Totals the falseness of all the nodes in a composition by lead, so that a replacement for one of the nodes can be scored
 * without comparing it with each of the others. The composition is not expected to change; one with different nodes needs
 * new totals.
 *
 * A search tries nodes at random from hundreds of megabytes of tables, so reading the falseness of each one from there means
 * waiting for main memory. These totals only need the lead numbers of the node, and are small enough to stay in the
 * processor's cache.
 *
 * @param falseLeads for each lead number, the numbers of the leads which are false against it
 * @author mark
 */
class FalseTotals(nodes: Array[Node], falseLeads: Array[Array[Int]])
{
	/** A lead has a separate position for each time it appears in the composition */
	private val nWords = (nodes.map(_.leadNumbers.length).sum+63)/64
	/** For each lead, a set of the positions in the composition which are false against it, with position n as bit n%64 of word n/64 */
	private val falsePositions = new Array[Long](falseLeads.length*nWords)
	/** For each node, the set of its positions */
	private val nodePositions = new Array[Long](nodes.length*nWords)
	/** For each lead, the number of nodes which are false against it */
	private val nFalseNodes = new Array[Int](falseLeads.length)

	countFalseness()

	private def countFalseness(): Unit =
	{
		val lastNodeCounted = Array.fill(falseLeads.length)(-1)
		var position = 0
		for (i <- nodes.indices; lead <- nodes(i).leadNumbers)
		{
			val word = position/64
			val bit = 1L<<(position%64)
			nodePositions(i*nWords + word)|= bit
			for (falseLead <- falseLeads(lead))
			{
				falsePositions(falseLead*nWords + word)|= bit
				if (lastNodeCounted(falseLead)!=i)
				{
					lastNodeCounted(falseLead) = i
					nFalseNodes(falseLead)+= 1
				}
			}
			position+= 1
		}
	}

	/**
	 * The falseness, counted in both directions, between the given node and every node of the composition except the one at
	 * position i. Doesn't include the internal falseness of any node.
	 */
	def falseAgainstOthers(node: Node, i: Int): Int =
		nodesFalseAgainstLeadsOf(node, i) + leadsFalseAgainst(node, i)

	/** Uses while loops because this is called for every move of a search */
	private def nodesFalseAgainstLeadsOf(node: Node, excluded: Int): Int =
	{
		val leads = node.leadNumbers
		var total = 0
		var i = 0
		while (i<leads.length)
		{
			total+= nFalseNodes(leads(i))
			var inExcluded = 0L
			var w = 0
			while (w<nWords)
			{
				inExcluded|= falsePositions(leads(i)*nWords + w) & nodePositions(excluded*nWords + w)
				w+= 1
			}
			if (inExcluded!=0)
				total-= 1
			i+= 1
		}
		total
	}

	/** Uses while loops because this is called for every move of a search */
	private def leadsFalseAgainst(node: Node, excluded: Int): Int =
	{
		val leads = node.leadNumbers
		var total = 0
		var w = 0
		while (w<nWords)
		{
			var positions = 0L
			var i = 0
			while (i<leads.length)
			{
				positions|= falsePositions(leads(i)*nWords + w)
				i+= 1
			}
			total+= java.lang.Long.bitCount(positions & ~nodePositions(excluded*nWords + w))
			w+= 1
		}
		total
	}
}
