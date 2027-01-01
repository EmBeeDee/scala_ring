package net.snowtiger.spliced.composition

import net.snowtiger.ringing.{NamedMethod, Row}
import net.snowtiger.spliced.search.{SearchDefinition, SearchDefinitionBase}
import net.snowtiger.spliced.search.SearchBaseTest.ThreeHomes
import net.snowtiger.spliced.tables.{Lead, Node, Tables}
import net.snowtiger.spliced.tables.TablesTest.{PealCalling, buildTables}
import org.junit.Assert._
import org.junit.Test

import scala.util.Random

/** Checks the totals kept up to date by replaceNode against ones added up from the nodes in the simplest way */
class ReplaceNodeTest
{
	import ReplaceNodeTest._

	@Test def onePart(): Unit = checkRandomReplacements(ThreeHomes, 1)

	@Test def threePart(): Unit = checkRandomReplacements(PealCalling, 3)

	@Test def withExcludedLeads(): Unit =
	{
		val comp = checkRandomReplacements(WithExcludedLeads, 1)
		assertTrue(comp.methodsUsed.contains(PealCalling.bristol))
	}

	private def checkRandomReplacements(searchDef: SearchDefinition, nParts: Int): Composition =
	{
		val tables = buildTables(searchDef)
		assertEquals(nParts, tables.compPlan.nparts)
		val random = new Random(1)
		def randomNode(lh: Row): Node = { val alts = tables.nodeAlternatives(lh); alts(random.nextInt(alts.length)) }

		var comp: Composition = Composition(tables.compPlan.calling.map{ (n)=> randomNode(n.startLH) }, tables)
		checkTotals(comp, tables)
		for (_ <- 1 to 300)
		{
			val i = random.nextInt(comp.nodes.size)
			val node = randomNode(comp.nodes(i).startLH)
			val expectedNodes = comp.nodes.updated(i, node)
			comp = comp.replaceNode(i, node)
			assertEquals(expectedNodes, comp.nodes)
			checkTotals(comp, tables)
		}
		comp
	}

	private def checkTotals(comp: Composition, tables: Tables): Unit =
	{
		val nodes = comp.nodes
		val plan = tables.compPlan
		val falseLeads = for (a <- nodes; b <- nodes if a.n!=b.n) yield (a.falseLeads&b.leads).size
		assertEquals(falseLeads.sum, comp.falseScore)
		val leads = nodes.flatMap(_.leadheadsForAllParts) ++ plan.excludedLeads.toList.map{ (lead)=> (lead.startLH, lead.method) }
		assertEquals(leads.map(_._2.leadLength).sum, comp.length)
		assertEquals(leads.map(_._2).toSet, comp.methodsUsed)
		val methods = comp.methodsUsed.toList
		assertEquals(methods.map{ (m)=> leads.count(_._2==m) }, comp.methodCounts(methods))
		assertEquals(comp.methodCounts(methods).sorted, comp.leadsPerMethodUsed.toList.sorted)
		val placeBells = for ((lh, method) <- leads; place <- 2 to lh.nbells) yield (method, lh.bellAt(place), place)
		assertEquals(placeBells.toSet.size, comp.atwScore)
		val rows = nodes.flatMap(_.toLeads).map(tables.leadTable.getInterned(_)).map(_.music) ++ plan.excludedLeads.map(tables.leadTable.getInterned(_).music)
		assertEquals(MusicCount.sumAll(rows).toString, comp.music.toString)
		assertEquals(MethodRunsTest.simplestLongestRun(nodes, plan.nparts), comp.longestNoComRun)
	}
}

object ReplaceNodeTest
{
	/** The excluded lead is in a method not otherwise used */
	object WithExcludedLeads extends SearchDefinitionBase
	{
		override val logger = ThreeHomes.logger
		val methods = ThreeHomes.methods
		val calling = ThreeHomes.calling
		override def getExcludedLeads = List(Lead(Row("17864523"), PealCalling.bristol))
		def scoreFn(comp: Composition) = ThreeHomes.scoreFn(comp)
	}
}
