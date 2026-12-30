package net.snowtiger.spliced.atw

import java.io.{OutputStream, PrintStream}

import net.snowtiger.ringing.{PN, Row}
import net.snowtiger.spliced.atw.construct.MethodLeads
import net.snowtiger.spliced.search.coursingorder.CoursingOrder
import org.junit.Assert._
import org.junit.Test

/** Checks the course-set plan against a rung peal which uses it: Mythical Beasts, 5152 23-spliced Surprise Major. */
class MythicalBeastsPlanTest
{
	import MythicalBeastsPlanTest._

	@Test def protoMethodsMoveTheirLeadOrder(): Unit =
	{
		assertEquals("13527486", ProtoMethod('A', 8).applyTo(Row(8)).toString)
		assertEquals("14263857", ProtoMethod('F', 8).applyTo(Row(8)).toString)
	}

	@Test def everySpliceIsARoundBlock(): Unit =
	{
		assertTrue(FiveLeadSplices.nonEmpty)
		for (splice <- FiveLeadSplices)
		{
			assertTrue(splice.toString, splice.leadheads.last.isRounds)
			assertEquals(splice.toString, 5, splice.leadNums.toSet.size)
			assertEquals(splice.toString, 0, splice.lhOrders.sum%7)
		}
	}

	@Test def callingMatchesThePublishedSplices(): Unit =
	{
		val infos = MatchCallingToSplices.doMatch(FiveLeadSplices, MatchCallingToSplices.parseCalling(Calling), CourseSets)
		val vamps = infos(2).availableSplices.map(_.methodString)
		assertTrue(vamps.mkString(","), vamps.contains("CBABF"))
	}

	@Test def methodLeadsAreTheOnesRung(): Unit =
	{
		// Abaia is the c group method starting the third set, and these are its lead heads in the peal, one per course
		val leads = MethodLeads(MethodCourse(8, 2, 0, CourseSets(2)), "c")
		assertEquals(List("16435278", "14257386", "15728463", "17846532", "18573624", "13682745", "12364857"),
			leads.course.leadheads.map(_.toString))
		val halfLead = PN.parse("56-56.14-56-36-14-58-16-58", 8)
		val lead = halfLead++halfLead.reverse.tail
		val leadhead = leads.course.leadheads.head
		assertEquals(leads.leadends.head, lead.foldLeft(leadhead)((r,pn)=> r.apply(pn)))
	}

	@Test def extenderNumbersLeadsFromRounds(): Unit =
	{
		val quiet = new PrintStream(new OutputStream { def write(b: Int): Unit = {} })
		val homeLead = Console.withOut(quiet){ NewAtwSetExtender.Method.leadCOPositions(0) }
		assertEquals("coursing order 53246 at lead 0", List(5,3,2,4,6).map(_-2), homeLead)
	}
}

object MythicalBeastsPlanTest
{
	val Calling = "W M M M W W H W W W H M W M M M W H W W M sH sH M H M M M H H M W H W W W H W M M H"

	/** Each list gives the coursing order rung when a course of methods starts at lead 0, 1, 2... */
	val CourseSets = List(
		"63425 25346 65243 63542 63254 25463 63524",
		"32465 62345 52643 53246 26543 32546 62534",
		"54632 24536 52436 45236 64235 54263 54326",
		"42356 62453 46253 24653 32654 42635 42563").map(_.split(' ').toList.map(CoursingOrder(_)))

	val FiveLeadSplices = new SpliceFinder(8).findCourseBuckets(5).values.flatten.flatMap(_.allRots.toSet).toList
}
