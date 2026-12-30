package net.snowtiger.spliced.atw.anneal

import org.junit.Assert._
import org.junit.Test

import scala.util.Random

class WholeCoursePlanFinderTest
{
	import WholeCoursePlanFinderTest._

	@Test def nineBlockFillsNineCourses(): Unit =
	{
		val finder = new WholeCoursePlanFinder(new Random(1))
		val block = Iterator.continually(finder.growNineBlock()).flatten.next()
		assertEquals(9, block.methods.size)
		assertEquals(9, block.courses.size)
		val leads = for (method <- block.methods; (course, lead) <- method.zipWithIndex) yield (course, lead)
		assertEquals("every lead rung once", 63, leads.toSet.size)
	}

	@Test def findsPlansOnWholeCourses(): Unit =
	{
		val plan = new WholeCoursePlanFinder(new Random(1)).findPlan()
		assertTrue(plan.toString, plan.isComplete)
		assertTrue(plan.toString, WholeCoursePlanFinder.canStart(plan))
		assertEquals(23, plan.letters.size)
		val courses = plan.leadHeads.map(AtwPlan.courseLead(_).get._1).groupBy(identity)
		assertEquals(23, courses.size)
		assertTrue(courses.values.forall(_.size==7))
		assertTrue(plan.lhGroups.values.groupBy(identity).values.forall(_.size<=6))
	}

	@Test def plansWithNoTrueStartsAreRejected(): Unit =
	{
		assertTrue(WholeCoursePlanFinder.canStart(AtwPlan.WholeCourses))
		assertTrue(NoTrueStarts.isComplete)
		assertFalse(WholeCoursePlanFinder.canStart(NoTrueStarts))
	}
}

object WholeCoursePlanFinderTest
{
	/** No choice of the first three changes for each method leaves this plan true. */
	val NoTrueStarts = AtwPlan("AeBeCeDeEeFeGfHaIaJdKdLaMdNdOaPcQfRbSfTaUaVbWc "+
			"MJNKOPL-NK-KOPLMJN-CsT-SsFEICGDHsRTUVQW-QsIsWSRTUVQsCGDHA-PLMJNKO-AHAEIBG-EsWSRTUV-UsIAG-JNKOPsWSRTU"+
			"VQsLM-DGBHCEI-BHBEsVQWSRsGDHFEsTUVQWsACBFAFDsSRsI-OPLMJ-LMJN-EICGDsRTUVQWsBCAFBFDsSsHF-OPLMJNK-KOP-")
}
