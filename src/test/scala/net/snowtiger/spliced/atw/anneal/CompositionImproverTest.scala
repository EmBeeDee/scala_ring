package net.snowtiger.spliced.atw.anneal

import net.snowtiger.spliced.atw.anneal.ProvedCompositions._
import org.junit.Assert._
import org.junit.Test

import scala.collection.mutable.ListBuffer
import scala.util.Random

class CompositionImproverTest
{
	private val tables = SmallTables

	/** Every way of choosing one candidate for each position with no marks shared. */
	private def allRefills(candidates: List[Array[MethodOption]]): List[List[MethodOption]] = candidates match
	{
		case Nil => List(Nil)
		case first::rest => for (others <- allRefills(rest); m <- first.toList; if others.forall(_.marks.intersect(m.marks).isEmpty)) yield m::others
	}

	@Test def refillIsTheBestThereIs(): Unit =
	{
		val random = new Random(1)
		var nRefilled = 0
		for (composition <- OnMythicalBeastsPlan; _ <- 1 to 10)
		{
			val chosen = chosenFrom(tables, composition)
			val empty = random.shuffle(chosen.indices.toList).take(7)
			val used = chosen.indices.diff(empty).flatMap(chosen(_).marks).toSet
			val candidates = empty.map(tables.options(_).filterNot(_.marks.exists(used.contains)))
			val values = candidates.flatten.map(m=> m -> random.nextInt(100).toDouble).toMap
			val best = allRefills(candidates).map(_.map(values).sum).max
			if (allRefills(candidates).size>1)
				nRefilled+= 1

			val refill = new BestRefill(candidates.toArray, values)
			assertEquals(best, refill.search(-1, 100000)(_=> true).get.map(values).sum, 1e-9)
			assertFalse(refill.cutShort)
			assertTrue("nothing beats the best", refill.search(best, 100000)(_=> true).isEmpty)
		}
		assertTrue("too few gaps with a choice of refills: "+nRefilled, nRefilled>=10)
	}

	@Test def refillIsTheBestOfManyChoices(): Unit =
	{
		val random = new Random(2)
		var nTopMethodsClash = 0
		for (_ <- 1 to 60)
		{
			val candidates = List.tabulate(4)(position=> Array.fill(12){
				val marks = random.shuffle((0 until 40).toList).take(5).toArray
				new MethodOption(position, Nil, marks, 0, random.nextInt(100), Array(), Array(), Array())
			})
			val refills = allRefills(candidates).map(_.map(_.methodMusic).sum)
			val refill = new BestRefill(candidates.toArray, _.methodMusic).search(-1, 1000000)(_=> true)
			assertEquals(if (refills.isEmpty) None else Some(refills.max), refill.map(_.map(_.methodMusic).sum))
			if (refills.nonEmpty && refills.max<candidates.map(_.map(_.methodMusic).max).sum)
				nTopMethodsClash+= 1
		}
		assertTrue("too easy: "+nTopMethodsClash, nTopMethodsClash>=30)
	}

	@Test def refillOnlyReturnsWhatIsAcceptable(): Unit =
	{
		val chosen = chosenFrom(tables, BestBalance)
		val refill = new BestRefill(tables.options.toArray, _.methodMusic)
		val best = refill.search(0, 100000)(_=> true).get
		assertTrue(best.map(_.methodMusic).sum>=chosen.map(_.methodMusic).sum)
		assertFalse(best.toSet==refill.search(0, 100000)(ms=> ms.toSet!=best.toSet).get.toSet)
	}

	@Test def refillSaysWhenItIsCutShort(): Unit =
	{
		val refill = new BestRefill(tables.options.toArray, _.methodMusic)
		refill.search(0, 3)(_=> true)
		assertTrue(refill.cutShort)
	}

	@Test def improvesOnTheCompositionGiven(): Unit =
	{
		val weights = MusicWeights(0.05, 1, 1)
		def value(chosen: Vector[MethodOption]) = weights.value(tables.score(chosen, weights))
		val start = chosenFrom(tables, MoreMethodMusic)
		val found = ListBuffer[Vector[MethodOption]]()
		var refills = 0
		new CompositionImprover(tables, weights, new Random(1)).improve(start, ()=> { refills+= 1; refills>200 })(found+= _)
		for (chosen <- found)
			assertTrue(tables.composition(chosen).isProved)
		assertTrue(value(found.toVector.maxBy(value))>=value(chosenFrom(tables, BestBalance)))
		assertTrue(value(chosenFrom(tables, BestBalance))>value(start))
	}
}
