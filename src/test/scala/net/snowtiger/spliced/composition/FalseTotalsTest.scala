package net.snowtiger.spliced.composition

import net.snowtiger.spliced.tables.{EmptyNode, Node}
import net.snowtiger.spliced.tables.TablesTest.{PealCalling, buildTables}
import org.junit.Assert._
import org.junit.Test

class FalseTotalsTest
{
	private val tables = buildTables(PealCalling)
	private val allNodes = tables.nodeAlternatives.values.flatten.toArray
	private val composition = tables.compPlan.calling.map{ (n)=> tables.nodeAlternatives(n.startLH).last }.toArray

	private def countInBothDirections(a: Node, b: Node) = (a.falseLeads&b.leads).size + (b.falseLeads&a.leads).size

	private def checkEveryNode(nodes: Array[Node]): Unit =
	{
		val totals = new FalseTotals(nodes, tables.falseLeadNumbers)
		for (i <- nodes.indices)
		{
			val others = nodes.patch(i, Nil, 1)
			for (node <- allNodes)
				assertEquals(others.map(countInBothDirections(node, _)).sum, totals.falseAgainstOthers(node, i))
		}
	}

	@Test def sameAsComparingWithEachNode(): Unit =
	{
		assertTrue(allNodes.exists{ (a)=> composition.exists{ (b)=> a.n!=b.n && countInBothDirections(a, b)>0 } })
		checkEveryNode(composition)
	}

	@Test def leadsInMoreThanOneNodeAreCountedEachTime(): Unit =
		checkEveryNode(composition ++ composition.take(2) ++ composition.take(1))

	@Test def nodesWithoutLeads(): Unit = checkEveryNode(EmptyNode(composition.head) +: composition.tail)

	@Test def singleNode(): Unit = checkEveryNode(composition.take(1))

	/** The leads of some nodes cross from one 64-bit word to the next */
	@Test def moreLeadsThanFitInOneWord(): Unit =
	{
		val nodes = Array.fill(8)(composition).flatten
		assertTrue(nodes.map(_.leadNumbers.length).sum>128)
		checkEveryNode(nodes)
	}
}
