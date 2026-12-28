package net.snowtiger.spliced.tables

import net.snowtiger.ringing.Row
import net.snowtiger.spliced.composition.Composition
import net.snowtiger.spliced.search.SearchBase
import net.snowtiger.spliced.search.SearchBaseTest.ThreeHomes
import org.junit.Assert._
import org.junit.Test

import scala.collection.immutable.TreeSet

class TablesTest
{
	private val search = new SearchBase(ThreeHomes)
	{
		def varyCompsUntilScoreMaximized(sortedSeeds: TreeSet[Composition]): Unit = {}
	}
	search.buildTables()
	private val tables = search.tables
	private val leads = tables.leadTable.getAll.toList
	private val rows: Map[Int, Set[Row]] = leads.map((lead)=> lead.n -> lead.getRows.toSet).toMap

	private def shareRows(a: Int, b: Int) = rows(a).intersect(rows(b)).nonEmpty

	@Test def leadsAreFalseExactlyWhenTheyShareRows(): Unit =
		for (a <- leads)
			assertEquals(a.toString, leads.map(_.n).filter(shareRows(a.n, _)).toSet, a.falseLeads.toSet)

	@Test def nodesInTableAreInternallyTrue(): Unit =
		for (nodes <- tables.nodeAlternatives.values; node <- nodes)
		{
			val leadRows = node.toLeads.flatMap(_.getRows)
			assertEquals(node.toString, leadRows.size, leadRows.toSet.size)
		}

	@Test def nodeFalseLeadsAreThoseSharingRowsWithAnyLead(): Unit =
		for (nodes <- tables.nodeAlternatives.values; node <- nodes)
			assertEquals(node.toString, leads.map(_.n).filter((n)=> node.leads.exists(shareRows(_, n))).toSet, node.falseLeads.toSet)

	@Test def rejectedNodesAreNotKept(): Unit =
		assertTrue(tables.nodeTable.getAll.forall(_.isInTable))
}
