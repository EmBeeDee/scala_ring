package net.snowtiger.ringing

import org.junit.Assert._
import org.junit.Test

import scala.collection.mutable.ListBuffer

class PNTest
{
	private val cross = PN("x")

	@Test def crossCanBeWrittenEitherWay(): Unit =
	{
		assertTrue(cross.isCross)
		assertEquals(cross, PN("-"))
		assertEquals("-", cross.toString)
		assertFalse(PN("14").isCross)
	}

	@Test def missingTerminatingPlacesAreAdded(): Unit =
	{
		assertEquals(PN("14"), PN("4", 8))
		assertEquals(PN("58"), PN("5", 8))
		assertEquals(PN("18"), PN("1", 8))
		assertEquals(PN("36"), PN("36", 8))
		assertEquals(PN("1"), PN("1", 7))
		assertEquals(cross, PN("x", 8))
	}

	@Test def parseSplitsIntoChanges(): Unit =
	{
		val expected = List(cross, PN("38"), cross, PN("14"), PN("58"), cross)
		assertEquals(expected, PN.parse("-38-14.58-"))
		assertEquals(expected, PN.parse("x3x4.5x", 8))
	}

	@Test def outputReversesParse(): Unit =
		for (s <- List("-38-14-1258-36-14-58-16-78", "34-58.14-58-36", "-38-14.58-", "14.58.36"))
			assertEquals(s, PN.output(PN.parse(s)))

	@Test def permuteSwapsAllPairsNotHeldByPlaces(): Unit =
	{
		assertEquals(Row("21436587"), Row(8).apply(cross))
		assertEquals(Row("21354768"), Row(8).apply(PN("38")))
		assertEquals(Row("13254768"), Row(8).apply(PN("18")))
		assertEquals(Row("12436587"), Row(8).apply(PN("12")))
		assertEquals(Row("1325476"), Row(7).apply(PN("1")))
	}

	@Test def everyChangeIsSelfInverse(): Unit =
		for (pn <- PN.generateAll(6))
			assertEquals(pn.toString, Row(6), Row(6).apply(pn).apply(pn))

	@Test def generateAllGivesEveryDistinctChangeExceptIdentity(): Unit =
	{
		val rows = PN.generateAll(6).map(Row(6).apply(_))
		assertEquals(12, rows.size)
		assertEquals(12, rows.toSet.size)
		assertFalse(rows.contains(Row(6)))
	}

	@Test def places(): Unit =
	{
		assertTrue(PN("1256").isPlace(1))
		assertTrue(PN("14").isPlace(4))
		assertFalse(PN("38").isPlace(1))
		assertFalse(cross.isPlace(1))
		assertEquals(4, PN("1256").nPlaces)
		assertEquals(0, cross.nPlaces)
	}

	@Test def allowsSwap(): Unit =
	{
		assertTrue(cross.allowsSwap(1))
		assertFalse(cross.allowsSwap(2))
		assertTrue(PN("38").allowsSwap(1))
		assertFalse(PN("14").allowsSwap(1))
		assertTrue(PN("14").allowsSwap(2))
		assertFalse(PN("1256").allowsSwap(1))
	}

	/** Swaps permitted by allowsSwap must be exactly those which permute carries out. */
	@Test def allowsSwapAgreesWithPermute(): Unit =
		for (pn <- PN.generateAll(6); place <- 1 to 5)
			assertEquals(pn+" at "+place, Row(6).apply(pn).bellAt(place)==place+1, pn.allowsSwap(place))

	@Test def swapsSignAgreesWithRowParity(): Unit =
		for (pn <- PN.generateAll(6))
			assertEquals(pn.toString, !Row(6).apply(pn).positive, pn.swapsSign(6))

	@Test def combineAndIntersect(): Unit =
	{
		assertEquals(PN("1278"), PN("78")+PN("12"))
		assertEquals(PN("1258"), PN("12")+PN("1258"))
		assertEquals(PN("14"), cross+PN("14"))
		assertEquals(PN("12"), PN("1256").intersection(PN("1278")))
		assertEquals(cross, PN("14").intersection(PN("36")))
	}

	@Test def reverseSwapsFrontAndBack(): Unit =
	{
		assertEquals(PN("58"), PN("14").reverse(8))
		assertEquals(PN("16"), PN("38").reverse(8))
		assertEquals(cross, cross.reverse(8))
	}

	@Test def shifting(): Unit =
	{
		assertEquals(PN("36"), PN("14").shiftUp(2))
		assertEquals(PN("14"), PN("36").shiftDown(2))
		assertEquals(PN("1670"), PN("1458").shiftUpAbove(3, 2))
		assertEquals(PN("1258"), PN("3458").shiftDownBelow(5, 2))
	}

	@Test def consecutivePlaces(): Unit =
	{
		assertEquals(List(PN("12"), PN("567")), PN("125670").consecutives)
		assertEquals(3, PN("125670").nConsecutives)
		assertEquals(Nil, PN("14").consecutives)
		assertTrue(PN("12").hasConsecutivePlacesWith(PN("14")))
		assertFalse(PN("38").hasConsecutivePlacesWith(PN("14")))
		assertFalse(cross.hasConsecutivePlacesWith(PN("14")))
	}

	@Test def disjointPlaces(): Unit =
	{
		assertTrue(PN("12").disjointPlaces(PN("56")))
		assertTrue(PN("56").disjointPlaces(PN("12")))
		assertFalse(PN("14").disjointPlaces(PN("36")))
		assertTrue(cross.disjointPlaces(PN("14")))
	}

	@Test def oddPairsCrossing(): Unit =
	{
		assertEquals(0, cross.oddPairsCrossing(8))
		assertEquals(0, PN("1256").oddPairsCrossing(6))
		assertEquals(4, PN("38").oddPairsCrossing(8))
		assertEquals(6, PN("1450").oddPairsCrossing(10))
	}

	@Test(expected = classOf[Exception]) def negativePlacesAreRejected(): Unit = PN(List(-1, 3))

	@Test def plainHuntComesRoundAfterTwelveChanges(): Unit =
	{
		val rows = PN.generateRows(Row(6), PN.parse("-16-16-16-16-16-16"))
		assertEquals(12, rows.size)
		assertEquals(12, rows.toSet.size)
		assertEquals(Row(6), rows.last)
	}

	@Test def generateChangesExcludesFinishRow(): Unit =
	{
		val pns = PN.parse("-16-")
		val buffer = ListBuffer[Row]()
		val finish = PN.generateChanges(Row(6), pns, buffer)
		assertEquals(List(Row("123456"), Row("214365"), Row("241635")), buffer.toList)
		assertEquals(Row("426153"), finish)
		assertEquals(finish, PN.generateLastRow(Row(6), pns))
	}

	@Test def countsNegativeRows(): Unit = assertEquals(2, PN.nNegativeRowsGenerated(PN.parse("-16"), 6))
}
