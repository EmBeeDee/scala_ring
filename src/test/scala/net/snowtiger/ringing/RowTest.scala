package net.snowtiger.ringing

import org.junit.Assert._
import org.junit.Test

class RowTest
{
	private def bells(row: String) = Row(row).asBellNumbers.toArray

	@Test def rounds(): Unit =
	{
		assertEquals(Row("12345678"), Row(8))
		assertTrue(Row(8).isRounds)
		assertFalse(Row("21345678").isRounds)
		assertEquals("Major", Row(8).stage)
		assertEquals("1234567890ET", Row(12).toString)
	}

	@Test def placesAndBells(): Unit =
	{
		val row = Row("4231")
		assertEquals(1, row.placeOf(4))
		assertEquals(4, row.placeOf(1))
		assertEquals(3, row.bellAt(3))
		assertEquals(List(4, 2, 3, 1), row.asBellNumbers)
		assertEquals(12, Row(12).bellAt(12))
	}

	@Test def applyPermutesPlacesAndPermuteByPermutesBells(): Unit =
	{
		assertEquals(Row("2341"), Row("4231").apply(Perm("2314")))
		assertEquals(Row("4312"), Row("4231").permuteBy(Perm("2314")))
	}

	@Test def parity(): Unit =
	{
		assertTrue(Row(8).positive)
		assertFalse(Row("2134").positive)
		assertTrue(Row("2143").positive)
		assertTrue(Row("2314").positive)
		assertFalse(Row("4231").positive)
		assertEquals(12, Row.generateAll(4).count(_.positive))
	}

	@Test def cycles(): Unit =
	{
		assertEquals(List(2, 3), Row("21453").cycleSizes)
		assertEquals(6, Row("21453").order)
		assertTrue(Row("21453").inSameCycle(2, 3))
		assertFalse(Row("21453").inSameCycle(0, 2))
	}

	@Test def distance(): Unit =
	{
		assertEquals(0, Row(6).distance(Row(6)))
		assertEquals(2, Row(6).distance(Row("213456")))
		assertEquals(6, Row(4).distance(Row("4231")))
	}

	@Test def shiftExtendAndExtract(): Unit =
	{
		assertEquals(Row("3245"), Row("2134").shift(1))
		assertEquals(Row("2134"), Row("3245").shift(-1))
		assertEquals(Row("16543278"), Row("65432").extendTo(8))
		assertEquals(Row("65432"), Row("16543278").extract(2, 6))
	}

	@Test def masking(): Unit =
	{
		val row = Row("13527486")
		assertEquals("****7*8*", row.maskFrontBells(6).toString)
		assertEquals("1***7*8*", row.maskFrontBellsNotTreble(6).toString)
		assertEquals("13*2*4**", row.maskBackBells(5).toString)
		assertTrue(row.matches(row.maskFrontBells(6)))
		assertFalse(Row(8).matches(row.maskFrontBells(6)))
	}

	@Test def pnBetweenRows(): Unit =
	{
		assertEquals(Some(PN("38")), Row("48672351").pnBetween(Row("84627531")))
		assertEquals(None, Row("1234").pnBetween(Row("3214")))
	}

	@Test def permutationBetweenRows(): Unit =
	{
		val a = Row("26143857")
		val b = Row("62148735")
		assertEquals(Perm("16843257"), a.permutationBetween(b))
		assertEquals(b, a.permuteBy(a.permutationBetween(b)))
		assertEquals(b, a.apply(a.permutationBetween2(b)))
	}

	@Test def generateGroupByPlacesReturnsToStart(): Unit =
	{
		val group = Row(8).generateGroupByPlaces(Perm("13527486"))
		assertEquals(7, group.toSet.size)
		assertEquals(Row(8), group.head)
	}

	@Test def plainBobRows(): Unit =
	{
		assertTrue(Row(8).isPlainBob)
		assertTrue(Row("13527486").isPlainBob)
		assertFalse(Row("12345687").isPlainBob)
	}

	@Test def coursingOrders(): Unit =
	{
		assertEquals("53246", Row(8).coursingOrder())
		assertEquals("53246", Row("13527486").coursingOrder(Perm("13527486")))
	}

	@Test def cyclicPermutations(): Unit =
	{
		assertTrue(Row("3412").isCyclicPermOf(Row(4)))
		assertFalse(Row("4321").isCyclicPermOf(Row(4)))
	}

	@Test def coursingPairs(): Unit =
	{
		assertTrue(Row(8).isCoursingPair(2, 3))
		assertTrue(Row(8).isCoursingPair(2, 4))
		assertTrue(Row(8).isCoursingPair(7, 8))
		assertFalse(Row(8).isCoursingPair(1, 2))
		assertFalse(Row(8).isCoursingPair(4, 5))
	}

	@Test def coursingPairsDoNotDependOnOrder(): Unit =
		for (a <- 1 to 8; b <- 1 to 8; if a!=b)
			assertEquals(a+","+b, Row.isCoursingPair(a, b, 8), Row.isCoursingPair(b, a, 8))

	@Test def coursingPairsForPrinciplesIncludeTreble(): Unit =
	{
		assertTrue(Row.isCoursingPairPrinciple(1, 2, 8))
		assertTrue(Row.isCoursingPairPrinciple(1, 3, 8))
		assertFalse(Row.isCoursingPairPrinciple(2, 3, 8))
	}

	@Test def coursingPairsForPrinciplesDoNotDependOnOrder(): Unit =
	{
		val inconsistent = for (a <- 1 to 8; b <- a+1 to 8;
			if Row.isCoursingPairPrinciple(a, b, 8) != Row.isCoursingPairPrinciple(b, a, 8)) yield (a, b)
		assertEquals("Pairs differing by order", Nil, inconsistent.toList)
	}

	@Test def runs(): Unit =
	{
		assertEquals(1, Row(8).countRunPositions(4))
		assertEquals(0, Row("13572468").countRunPositions(4))
	}

	@Test def potentialRuns(): Unit =
		for (r <- List("5678", "6587", "2345", "5432", "3254", "4523", "4678", "5378", "8735", "8764", "7853", "7846"))
		{
			assertTrue(r, Row.isPotentialRun(bells(r), 8, false))
			assertTrue(r, Row.isPotentialRun(bells(r), 8, true))
		}

	@Test def potentialRunsNeedingSwap(): Unit =
		for (r <- List("6578", "5687", "4687", "3578", "5387"))
		{
			assertFalse(r, Row.isPotentialRun(bells(r), 8, false))
			assertTrue(r, Row.isPotentialRun(bells(r), 8, true))
		}

	@Test def notPotentialRuns(): Unit =
		for (r <- List("3678", "7658"))
			assertFalse(r, Row.isPotentialRun(bells(r), 8, true))

	@Test def generateAllRows(): Unit =
	{
		assertEquals(24, Row.generateAll(4).toSet.size)
		assertEquals(60, Row.genPositiveTenorsTogetherCourseHeads(8).toSet.size)
	}
}
