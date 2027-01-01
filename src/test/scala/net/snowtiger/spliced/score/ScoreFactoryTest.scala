package net.snowtiger.spliced.score

import net.snowtiger.spliced.search.SearchBaseTest.ThreeHomes
import net.snowtiger.spliced.tables.TablesTest.buildTables
import net.snowtiger.spliced.composition.Composition
import org.junit.Assert._
import org.junit.Test

class ScoreFactoryTest
{
	@Test def softMagnetFallsGentlyFromFullAtw(): Unit =
		assertEquals(List(300, 272, 150, 100), List(0, 1, 10, 20).map(ScoreFactory.softAtwMagnetScore(_)))

	@Test def softMagnetCountsItemsMissingFromEveryMethod(): Unit =
	{
		val tables = buildTables(ThreeHomes)
		val comp = Composition(tables.compPlan.calling.map{ (n)=> tables.nodeAlternatives(n.startLH).head }, tables)
		val nMissing = ThreeHomes.methods.size*49 - comp.atwScore
		assertTrue(nMissing>0)
		assertEquals(ScoreFactory.softAtwMagnetScore(nMissing), ScoreFactory.softAtwMagnetScore(comp))
	}

	@Test def slidingBalanceRewardsMostUpToSixtyPercent(): Unit =
		assertEquals(List(0, 300, 500, 600, 678, 710, 730),
			List(0.0, 30.0, 50.0, 60.0, 70.0, 80.0, 100.0).map(ScoreFactory.slidingBalanceScore(_)))

	@Test def slidingBalanceAlwaysRisesByLessAndLess(): Unit =
	{
		val scores = (0 to 100 by 5).map((percent)=> ScoreFactory.slidingBalanceScore(percent.toDouble))
		val gains = scores.tail.zip(scores).map{ case (next, previous) => next-previous }
		assertTrue(gains.forall(_>0))
		assertTrue(gains.tail.zip(gains).forall{ case (next, previous) => next<=previous+1 })
	}

	@Test def slidingBalanceComparesLeastAndMostUsedMethods(): Unit =
	{
		val tables = buildTables(ThreeHomes)
		val comps = tables.nodeAlternatives(tables.compPlan.calling.head.startLH).take(50).map{ (first)=>
			Composition(first::tables.compPlan.calling.tail.map{ (n)=> tables.nodeAlternatives(n.startLH).head }, tables) }
		for (comp <- comps)
		{
			val counts = comp.methodCounts(ThreeHomes.methods)
			assertEquals(ScoreFactory.slidingBalanceScore(100.0*counts.min/counts.max), ScoreFactory.slidingBalanceScore(comp, 2))
			assertEquals("A method is missing", 0, ScoreFactory.slidingBalanceScore(comp, 3))
		}
		assertTrue(comps.map(ScoreFactory.slidingBalanceScore(_, 2)).distinct.size>1)
	}
}
