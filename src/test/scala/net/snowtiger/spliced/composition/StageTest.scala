package net.snowtiger.spliced.composition

import org.junit.Assert._
import org.junit.Test

class StageTest
{
	private val major = Stage(8)

	@Test def leadheadsByNumberStartsWithRounds(): Unit =
		assertEquals(List("12345678", "13527486", "15738264", "17856342", "18674523", "16482735", "14263857"),
			major.LeadheadsByNumber.map(_.toString))

	@Test def stageLeadheadsEndsWithRounds(): Unit =
	{
		assertEquals("13527486", major.StageLeadheads.head.toString)
		assertTrue(major.StageLeadheads.last.isRounds)
		assertEquals(major.LeadheadsByNumber.toSet, major.StageLeadheads.toSet)
	}
}
