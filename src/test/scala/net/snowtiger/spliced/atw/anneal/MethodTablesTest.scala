package net.snowtiger.spliced.atw.anneal

import net.snowtiger.spliced.atw.anneal.ProvedCompositions._
import org.junit.Assert._
import org.junit.Test

class MethodTablesTest
{
	private val weights = MusicWeights(0.1, 1, 1)
	private val tables = SmallTables
	private def score(composition: AtwComposition) = tables.score(chosenFrom(tables, composition), weights)

	@Test def rowNumbersFollowTheChanges(): Unit =
	{
		assertEquals(40320, MajorRows.size)
		val halfLead = BestBalance.methods('A')
		val rows = halfLead.scanLeft(net.snowtiger.ringing.Row(8))((r, pn)=> r.apply(pn))
		val numbers = halfLead.scanLeft(MajorRows.numberOf(rows.head))((n, pn)=> MajorRows.after(pn)(n))
		assertEquals(rows, numbers.map(MajorRows.rows(_)))
	}

	@Test def scoresMatchTheOriginalSearch(): Unit =
	{
		assertEquals("739 (145/32)", score(MythicalBeasts).toString)
		assertEquals("883 (139/35)", score(BestBalance).toString)
		assertEquals("902 (139/34)", score(MoreMethodMusic).toString)
		assertEquals("977 (136/24Q)", score(MusicalMethods).toString)
	}

	@Test def marksIncludeEveryRowTheMethodRings(): Unit =
		for (method <- chosenFrom(tables, BestBalance))
		{
			val letter = tables.plan.letters(method.position)
			val rung = BestBalance.rows.grouped(32).zip(BestBalance.plan.leads).filter(_._2.letter==letter).flatMap(_._1).map(MajorRows.numberOf).toSet
			assertEquals(224, rung.size)
			assertEquals(rung, method.marks.filter(_<MajorRows.size).toSet)
			assertEquals("seven blue lines and the work above the treble", 8, method.marks.count(_>=MajorRows.size))
		}

	@Test def onlyProvedCompositionsAreComplete(): Unit =
	{
		for (composition <- OnMythicalBeastsPlan)
			assertTrue(tables.isComplete(chosenFrom(tables, composition)))
		val mixed = chosenFrom(tables, BestBalance).updated(tables.plan.letters.indexOf('T'), chosenFrom(tables, MusicalMethods)(tables.plan.letters.indexOf('T')))
		assertFalse(tables.composition(mixed).isTrue)
		assertFalse(tables.isComplete(mixed))
	}

	@Test def sharedBlueLinesAreClashes(): Unit =
	{
		// The same method in two positions rings different rows but the same lines
		val twice = tablesOf(List(BestBalance, swap(BestBalance, 'K', "-38-14-56-16-12-58-14-58")))
		val lessnessTwice = twice.plan.letters.indices.filter(i=> "KL".contains(twice.plan.letters(i))).flatMap(i=>
			twice.options(i).filter(_.halfLead==BestBalance.methods('L')))
		assertEquals(2, lessnessTwice.size)
		assertEquals(8, lessnessTwice.head.marks.toSet.intersect(lessnessTwice.last.marks.toSet).count(_>=MajorRows.size))
	}
}
