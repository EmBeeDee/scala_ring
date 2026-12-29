package net.snowtiger.spliced.search

import net.snowtiger.spliced.composition.Composition
import net.snowtiger.spliced.search.SearchBaseTest.ThreeHomes
import org.junit.Assert._
import org.junit.Test

import scala.util.Random

class StochasticTunnellingSearchTest
{
	private val search = new StochasticTunnellingSearch(ThreeHomes, 5000, 1.0/2000)

	@Test def tunnelEnergyIsZeroAtBestAndFlattensAbove(): Unit =
	{
		assertEquals(0.0, search.tunnelEnergy(-5000, -5000), 0.0)
		assertEquals(1-math.exp(-1), search.tunnelEnergy(-3000, -5000), 1e-9)
		val nearBest = search.tunnelEnergy(-4000, -5000)-search.tunnelEnergy(-5000, -5000)
		val farAbove = search.tunnelEnergy(16000, -5000)-search.tunnelEnergy(15000, -5000)
		assertTrue(farAbove > 0)
		assertTrue(farAbove < nearBest/1000)
		assertTrue(search.tunnelEnergy(2000000, -5000) <= 1.0)
	}

	@Test def betterAndEqualMovesAlwaysAccepted(): Unit =
		for (_ <- 1 to 100)
		{
			assertTrue(search.acceptMove(0.5, 0.4, 1000000))
			assertTrue(search.acceptMove(0.5, 0.5, 1000000))
			assertTrue(search.acceptMove(0.0, -0.1, 1000000))
		}

	@Test def worseMovesDependOnBeta(): Unit =
	{
		def accepted(beta: Double) = (1 to 10000).count((_)=> search.acceptMove(0.1, 0.2, beta))
		assertEquals(0, accepted(10000))
		assertEquals(10000*math.exp(-1), accepted(10).toDouble, 300)
		assertEquals(10000, accepted(0))
	}

	@Test def betaCoolsWhenTunnellingAndHeatsWhenStuck(): Unit =
	{
		assertTrue(search.adjustBeta(1000, 0.5) > 1000)
		assertTrue(search.adjustBeta(1000, 0.0) < 1000)
	}

	@Test def neverHotterThanMaxTemperature(): Unit =
	{
		val hottest = (1 to 1000).foldLeft(1000.0)((beta, _)=> search.adjustBeta(beta, 0.0))
		assertEquals(search.maxTemperature, 1/(hottest/2000), 1e-9)
	}

	@Test def searchImprovesOnSeedAndReturnsBestFound(): Unit =
	{
		val seed = new StochasticTunnellingSearch(ThreeHomes).buildTables().head
		val found = search.varyFromSeed()
		assertTrue(found.head.score > seed.score)
		assertEquals(ThreeHomes.methods.toSet, found.head.methodsUsed)
		assertEquals(found.head.score, found.map(_.score).max)
	}

	@Test def reheatsFromBestWhenFrozen(): Unit =
	{
		Random.setSeed(1)
		var scoreBeforeMove: Option[Int] = None
		var frozenScores = List[Int]()
		var restarts = List[(Int, Int)]()
		var justReheated = false
		val freezing = new StochasticTunnellingSearch(ThreeHomes, 20000, 1.0/2000)
		{
			override val movesBeforeReheat = 500
			override def adjustBeta(beta: Double, averageTunnelE: Double) = 1e12
			override def minBeta =
			{
				// No moves have been made when this sets the starting temperature
				for (score <- scoreBeforeMove)
				{
					frozenScores::= score
					justReheated = true
				}
				super.minBeta
			}
			override def randomMoveAllowFalse(comp: Composition, triesLeft: Int) =
			{
				if (justReheated)
					restarts::= (comp.score, bestComps.head.score)
				justReheated = false
				scoreBeforeMove = Some(comp.score)
				super.randomMoveAllowFalse(comp, triesLeft)
			}
		}
		val best = freezing.varyFromSeed().head
		assertTrue("Never froze below the best", frozenScores.exists(_ < best.score))
		assertFalse(restarts.isEmpty)
		for ((restartScore, bestScore) <- restarts)
			assertEquals(bestScore, restartScore)
	}
}
