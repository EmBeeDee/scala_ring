package net.snowtiger.spliced.atw.anneal

import net.snowtiger.spliced.atw.anneal.ProvedCompositions._
import org.junit.Assert._
import org.junit.Test

class Atw23SearchTest
{
	private val weights = MusicWeights(0.1, 1, 1)
	private val tables = SmallTables

	@Test def annealsAndImprovesToProvedCompositions(): Unit = quietly
	{
		val search = new Atw23Search(tables, weights, 2, 1)
		assertTrue(search.best.isEmpty)
		search.anneal(2, 50000)
		assertTrue(search.best.nonEmpty)
		val annealed = weights.value(search.best.head._1)
		search.improve(1)
		assertTrue(weights.value(search.best.head._1)>=annealed)
		for ((score, chosen) <- search.best)
		{
			assertTrue(tables.composition(chosen).isProved)
			assertEquals(score, tables.score(chosen, weights))
		}
	}

	@Test def keepsOnlyCompositionsNotBeatenInEveryWay(): Unit = quietly
	{
		val search = new Atw23Search(tables, weights, 1, 2)
		search.anneal(2, 50000)
		val scores = search.best.map(_._1)
		for (a <- scores; b <- scores; if a ne b)
			assertFalse(a+" beats "+b, a.methodMusic>=b.methodMusic && a.music.total>=b.music.total && a.music.r5678>=b.music.r5678)
	}

	@Test def improvingNothingDoesNothing(): Unit =
	{
		val search = new Atw23Search(tables, weights, 1, 3)
		search.improve(5)
		assertTrue(search.best.isEmpty)
	}
}
