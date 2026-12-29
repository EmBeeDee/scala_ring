package net.snowtiger.spliced.composition

import net.snowtiger.spliced.tables.Node

/**
 * Totals the falseness of all the nodes in a composition by lead, so that a replacement for one of the nodes can be scored
 * without comparing it with each of the others. The composition is not expected to change; one with different nodes needs
 * new totals.
 *
 * Sets of leads are held as arrays of 64-bit words, in the same way as a BitSet: lead n is bit n%64 of word n/64.
 *
 * @author mark
 */
class FalseTotals(nodes: Array[Node])
{
	/** Always includes the leads of the nodes, because every lead is false against itself */
	private val nWords = nodes.map(_.falseLeadWords.length).max
	/** For each lead, the number of nodes which are false against it */
	private val nFalseNodes = new Array[Int](nWords*64)
	private val leadWords = new Array[Long](nWords)
	/** Holds a lead again each time it is found in another node, because leadWords can only hold it once */
	private var repeatedLeads: List[Int] = Nil

	for (node <- nodes)
	{
		countFalseLeads(node.falseLeadWords)
		for (lead <- node.leadNumbers)
		{
			val bit = 1L<<(lead%64)
			if ((leadWords(lead/64)&bit)==0)
				leadWords(lead/64)|= bit
			else
				repeatedLeads = lead::repeatedLeads
		}
	}

	private def countFalseLeads(falseLeadWords: Array[Long]): Unit =
		for (w <- falseLeadWords.indices)
		{
			var word = falseLeadWords(w)
			while (word!=0)
			{
				nFalseNodes(w*64 + java.lang.Long.numberOfTrailingZeros(word))+= 1
				// Clears the lowest bit
				word&= word-1
			}
		}

	/**
	 * The falseness, counted in both directions, between the given node and every node of the composition except the one at
	 * position i. Doesn't include the internal falseness of any node.
	 */
	def falseAgainstOthers(node: Node, i: Int): Int =
		nodesFalseAgainstLeadsOf(node) + leadsFalseAgainst(node) - node.countFalseLeadsIn(nodes(i)) - nodes(i).countFalseLeadsIn(node)

	/** Uses a while loop because this is called for every move of a search */
	private def nodesFalseAgainstLeadsOf(node: Node): Int =
	{
		val leads = node.leadNumbers
		var total = 0
		var i = 0
		while (i<leads.length)
		{
			if (leads(i)<nFalseNodes.length)
				total+= nFalseNodes(leads(i))
			i+= 1
		}
		total
	}

	/** Uses a while loop because this is called for every move of a search */
	private def leadsFalseAgainst(node: Node): Int =
	{
		val falseLeadWords = node.falseLeadWords
		val n = math.min(falseLeadWords.length, nWords)
		var total = 0
		var i = 0
		while (i<n)
		{
			total+= java.lang.Long.bitCount(falseLeadWords(i)&leadWords(i))
			i+= 1
		}
		if (repeatedLeads.isEmpty) total else total + repeatedLeads.count(node.falseLeads.contains(_))
	}
}
