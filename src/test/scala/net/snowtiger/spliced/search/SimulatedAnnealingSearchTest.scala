package net.snowtiger.spliced.search

import java.io.{ByteArrayOutputStream, PrintStream}

import net.snowtiger.spliced.search.SearchBaseTest.ThreeHomes
import org.junit.Assert._
import org.junit.Test

class SimulatedAnnealingSearchTest
{
	private val log = new ByteArrayOutputStream()

	private def progressLines = log.toString.linesIterator.filter(_.contains("moves, temperature")).toList

	@Test def singleAnnealLogsProgressAtRegularIntervals(): Unit =
	{
		val search = new SimulatedAnnealingSearch(ThreeHomes)
		{
			override val out = new PrintStream(log, true)
			override val annealingMoves = 2000
			override val progressReports = 4
		}
		val best = search.varyFromSeed().head
		assertEquals(List(500, 1000, 1500, 2000), progressLines.map(_.takeWhile(_!=' ').filter(_.isDigit).toInt))
		// Compositions can tie for the best score, so the one logged is not always the one returned
		assertTrue(progressLines.last.split("best ").last.contains("Score="+best.score+","))
		assertTrue(progressLines.forall(_.matches("""[\d,]+ moves, temperature [\d.]+, [\d,]+ moves/s, now .*""")))
	}

	@Test def repeatedAnnealingDoesNotLogProgressOfEachAnneal(): Unit =
	{
		val search = new RepeatedAnnealingSearch(ThreeHomes, 2000, -1L)
		{
			override val out = new PrintStream(log, true)
		}
		search.varyFromSeed()
		assertTrue(log.toString.contains("reseeding with k="))
		assertEquals(Nil, progressLines)
	}
}
