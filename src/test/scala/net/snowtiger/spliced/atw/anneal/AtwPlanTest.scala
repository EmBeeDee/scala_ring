package net.snowtiger.spliced.atw.anneal

import net.snowtiger.ringing.Row
import net.snowtiger.spliced.atw.MythicalBeastsPlanTest
import net.snowtiger.spliced.search.coursingorder.CoursingOrder
import org.junit.Assert._
import org.junit.Test

class AtwPlanTest
{
	private val plans = List(AtwPlan.MythicalBeasts, AtwPlan.WholeCourses)

	@Test def knownPlansAreComplete(): Unit =
		for (plan <- plans)
		{
			assertEquals(161, plan.leads.size)
			assertEquals(23, plan.letters.size)
			assertTrue(plan.comesRound)
			assertTrue(plan.isComplete)
		}

	@Test def callsAndChangesOfMethodAreCounted(): Unit =
	{
		assertEquals((39, 2, 156), (AtwPlan.MythicalBeasts.nBobs, AtwPlan.MythicalBeasts.nSingles, AtwPlan.MythicalBeasts.changesOfMethod))
		assertEquals((18, 20, 158), (AtwPlan.WholeCourses.nBobs, AtwPlan.WholeCourses.nSingles, AtwPlan.WholeCourses.changesOfMethod))
	}

	@Test def planCanBeWrittenAndReadBack(): Unit =
		for (plan <- plans)
			assertEquals(plan, AtwPlan(plan.toString))

	@Test def spoiltPlansAreNotComplete(): Unit =
		for (plan <- plans)
		{
			val firstCall = plan.leads.indexWhere(_.call!=AtwPlan.Plain)
			val callMissed = plan.copy(leads = plan.leads.updated(firstCall, plan.leads(firstCall).copy(call = AtwPlan.Plain)))
			assertFalse(callMissed.isComplete)
			assertFalse(plan.copy(leads = plan.leads.init).isComplete)
			val groupsSwapped = plan.copy(lhGroups = plan.lhGroups+('A' -> "b"))
			assertFalse(groupsSwapped.isComplete)
		}

	@Test def plansMustBeAllTheWork(): Unit =
		for (plan <- plans)
		{
			// Exchanging two methods with the same lead head group leaves every lead head and lead end as it was
			val a = 0
			val b = plan.leads.indexWhere(lead=> lead.letter!=plan.leads(a).letter && plan.lhGroups(lead.letter)==plan.lhGroups(plan.leads(a).letter))
			val exchanged = plan.copy(leads = plan.leads.updated(a, plan.leads(a).copy(letter = plan.leads(b).letter)).
				updated(b, plan.leads(b).copy(letter = plan.leads(a).letter)))
			assertEquals(plan.leadHeads, exchanged.leadHeads)
			assertTrue(exchanged.comesRound)
			assertFalse(exchanged.isComplete)
		}

	@Test def methodLeadsAreTheLeadsRung(): Unit =
		for (plan <- plans; (letter, method) <- plan.letters.zip(plan.methodLeads))
		{
			val rung = plan.leads.zip(plan.leadHeads).filter(_._1.letter==letter).map(_._2)
			assertEquals(rung.toSet, method.course.leadheads.toSet)
			assertEquals(plan.lhGroups(letter), method.lhGroup)
		}

	@Test def mythicalBeastsUsesTheOriginalCourseSets(): Unit =
	{
		// Up to which bell is which, since a one-part composition can start from any of its course heads
		def coursesUsed(sets: Iterable[Iterable[CoursingOrder]]) = CoursingOrder.positive.map(by=> sets.flatten.map(_.permBellsBy(by)).toSet).toSet
		assertTrue(coursesUsed(AtwPlan.MythicalBeasts.methodLeads.map(_.course.cos)).contains(MythicalBeastsPlanTest.CourseSets.flatten.toSet))
	}

	@Test def courseLeadGivesCoursingOrderAndLeadNumber(): Unit =
	{
		assertEquals(Some((CoursingOrder("53246"), 0)), AtwPlan.courseLead(Row(8)))
		assertEquals(Some((CoursingOrder("53246"), 1)), AtwPlan.courseLead(Row("13527486")))
		assertEquals(Some((CoursingOrder("54326"), 0)), AtwPlan.courseLead(CoursingOrder("54326").toCourseHead(8)))
		assertEquals(None, AtwPlan.courseLead(Row("17345628")))
	}
}
