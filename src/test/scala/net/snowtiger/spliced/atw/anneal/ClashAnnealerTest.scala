package net.snowtiger.spliced.atw.anneal

import java.util.SplittableRandom

import net.snowtiger.spliced.atw.anneal.ProvedCompositions._
import org.junit.Assert._
import org.junit.Test

import scala.collection.mutable.ListBuffer

class ClashAnnealerTest
{
	private val weights = MusicWeights(0.1, 1, 1)
	private val tables = SmallTables
	private def annealer(seed: Long) = new ClashAnnealer(tables, weights, 16, 0.1, new SplittableRandom(seed))

	/** Counts clashes the slow way, from the marks used by every pair of methods. */
	private def countClashes(chosen: Vector[MethodOption]) =
	{
		val shared = chosen.combinations(2).map(p=> p.head.marks.toSet.intersect(p.last.marks.toSet).size).sum
		shared+4*chosen.groupBy(_.start).values.map(ms=> math.max(0, ms.size-MethodTables.MaxSameStart)).sum
	}

	@Test def clashesAreCountedCorrectlyAsMethodsChange(): Unit =
	{
		val search = annealer(1)
		assertTrue(search.nClashes>0)
		assertEquals(countClashes(search.chosen), search.nClashes)
		for (_ <- 1 to 20)
		{
			search.anneal(50, 20, 10, ()=> false)(_=> ())
			assertEquals(countClashes(search.chosen), search.nClashes)
		}
	}

	@Test def findsCompleteCompositionsWhichAreProved(): Unit =
	{
		val found = ListBuffer[Vector[MethodOption]]()
		for (seed <- 1 to 5)
			annealer(seed).anneal(100000, 0.95, 0.3, ()=> false)(found+= _)
		assertTrue(found.nonEmpty)
		for (chosen <- found)
		{
			assertEquals(0, countClashes(chosen))
			assertTrue(tables.composition(chosen).isProved)
		}
	}

	@Test def sameSeedGivesSameResult(): Unit =
	{
		val results = List.fill(2){
			val search = annealer(3)
			search.anneal(20000, 0.95, 0.3, ()=> false)(_=> ())
			search.chosen.map(_.toString)
		}
		assertEquals(results.head, results.last)
	}

	@Test def stopsWhenTold(): Unit =
	{
		val search = annealer(1)
		search.anneal(Long.MaxValue, 0.95, 0.3, ()=> true)(_=> ())
	}
}
