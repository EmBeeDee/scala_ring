package net.snowtiger.spliced.atw.anneal

import net.snowtiger.spliced.atw.anneal.ProvedCompositions._
import org.junit.Assert._
import org.junit.Test

class AtwCompositionTest
{
	@Test def provedCompositionsAreProved(): Unit =
		for (composition <- WholeCourses::OnMythicalBeastsPlan)
		{
			assertEquals(5152, composition.rows.toSet.size)
			assertTrue(composition.comesRound)
			assertTrue(composition.isTrue)
			assertTrue(composition.isAllTheWork)
			assertEquals(161, composition.differentLeads)
			assertTrue(composition.isProved)
		}

	@Test def musicIsScoredFromTheBestStart(): Unit =
	{
		assertEquals("145/32", MythicalBeasts.music.toString)
		assertEquals("139/35", BestBalance.music.toString)
		assertEquals("136/24Q", MusicalMethods.music.toString)
		assertEquals("135/35", WholeCourses.music.toString)
	}

	@Test def falseCompositionIsNotProved(): Unit =
	{
		val mixed = BestBalance.copy(methods = BestBalance.methods+('T' -> MusicalMethods.methods('T')))
		assertTrue(mixed.comesRound)
		assertFalse(mixed.isTrue)
		assertFalse(mixed.isProved)
	}

	@Test def repeatedMethodRepeatsItsLeads(): Unit =
	{
		// Lessness has the same lead head group as the method it replaces, so only the rows and lines give it away
		val twice = swap(BestBalance, 'K', "-38-14-56-16-12-58-14-58")
		assertTrue(twice.comesRound)
		assertTrue(twice.isAllTheWork)
		assertEquals(154, twice.differentLeads)
		assertFalse(twice.isProved)
	}

	@Test def wrongLeadHeadGroupDoesNotComeRound(): Unit =
		assertFalse(swap(BestBalance, 'A', "-38-14-56-16-12-58-14-58").isProved)

	@Test def methodsCanBeWrittenAndReadBack(): Unit =
		for (composition <- WholeCourses::OnMythicalBeastsPlan)
			assertEquals(composition, AtwComposition(composition.plan, composition.halfLeads))

	@Test def printsTheCallingByCourse(): Unit =
	{
		val lines = BestBalance.toString.split('\n').toList
		assertTrue(lines.head, lines.head.contains("139/35, 161 different leads"))
		assertEquals(List("53246  V-", "53462  VA-", "34562  HGLIT-"), lines.slice(2, 5))
		assertTrue(lines.contains("L f -38-14-56-16-12-58-14-58"))
	}
}
