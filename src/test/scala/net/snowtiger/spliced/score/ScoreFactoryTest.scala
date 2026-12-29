package net.snowtiger.spliced.score

import net.snowtiger.spliced.search.SearchBaseTest.ThreeHomes
import net.snowtiger.spliced.tables.TablesTest.buildTables
import net.snowtiger.spliced.composition.Composition
import org.junit.Assert._
import org.junit.Test

class ScoreFactoryTest
{
	@Test def softMagnetFallsGentlyFromFullAtw(): Unit =
		assertEquals(List(800, 727, 400, 266), List(0, 1, 10, 20).map(ScoreFactory.softAtwMagnetScore(_)))

	@Test def softMagnetCountsItemsMissingFromEveryMethod(): Unit =
	{
		val tables = buildTables(ThreeHomes)
		val comp = Composition(tables.compPlan.calling.map{ (n)=> tables.nodeAlternatives(n.startLH).head }, tables)
		val nMissing = ThreeHomes.methods.size*49 - comp.atwScore
		assertTrue(nMissing>0)
		assertEquals(ScoreFactory.softAtwMagnetScore(nMissing), ScoreFactory.softAtwMagnetScore(comp))
	}
}
