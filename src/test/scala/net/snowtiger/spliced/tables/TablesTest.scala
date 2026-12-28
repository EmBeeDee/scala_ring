package net.snowtiger.spliced.tables

import net.snowtiger.ringing.{NamedMethod, Row}
import net.snowtiger.spliced.composition.Composition
import net.snowtiger.spliced.search.{SearchBase, SearchDefinition, SearchDefinitionBase}
import net.snowtiger.spliced.search.SearchBaseTest.ThreeHomes
import org.junit.Assert._
import org.junit.Test

import scala.collection.immutable.TreeSet

class TablesTest
{
	import TablesTest._

	private val tables = buildTables(ThreeHomes)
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

	@Test def prunesExactlyTheNodesFalseWithEveryAlternativeSomewhere(): Unit =
	{
		val tables = buildTables(PealCalling)
		var expected: Map[Row, Set[Node]] = tables.nodeTable.getAll.toSet.groupBy((node: Node)=> node.startLH)
		val nUnpruned = expected.values.map(_.size).sum
		def usable(node: Node) = expected.forall{ case (lh, alts)=> lh==node.startLH || alts.exists((alt)=> node.trueWith(alt.leads)) }
		var size = -1
		while (size != expected.values.map(_.size).sum)
		{
			size = expected.values.map(_.size).sum
			expected = expected.map{ case (lh, alts)=> lh -> alts.filter(usable) }
		}
		assertTrue("Nothing to prune", size < nUnpruned)
		assertEquals(expected, tables.nodeAlternatives.map{ case (lh, alts)=> lh -> alts.toSet })
	}
}

object TablesTest
{
	def buildTables(searchDef: SearchDefinition): Tables =
	{
		val search = new SearchBase(searchDef)
		{
			def varyCompsUntilScoreMaximized(sortedSeeds: TreeSet[Composition]): Unit = {}
		}
		search.buildTables()
		search.tables
	}

	/** Long enough for some nodes to be false with every alternative in another position */
	object PealCalling extends SearchDefinitionBase
	{
		override val logger = ThreeHomes.logger
		val cornwall = NamedMethod("Cornwall", 8, "-56-14-56-38-14-58-14-58", "18")
		val bristol = NamedMethod("Bristol", 8, "-58-14.58-58.36.14-14.58-14-18", "18")
		val methods = List(cornwall, bristol)
		val calling = "B WWBM BH WBBBBH B W"
		def scoreFn(comp: Composition) = ThreeHomes.scoreFn(comp)
	}
}
