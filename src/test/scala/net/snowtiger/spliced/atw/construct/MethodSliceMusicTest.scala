package net.snowtiger.spliced.atw.construct

import net.snowtiger.ringing.{PN, Row}
import org.junit.Assert._
import org.junit.Test

class MethodSliceMusicTest
{
	private val lessness = PN.parse("-38-14-56-16-12-58-14-58", 8).take(15).scanLeft(Row(8))((r,pn)=> r.apply(pn))
	private def music(rows: Seq[Row]) = rows.foldLeft(new MethodSliceMusic())((m,r)=> m.add(r))

	@Test def cumulativeMusicSumsTheSlices(): Unit =
	{
		val m = music(lessness)
		assertEquals((1 to 8).toSet, m.perSlice.keySet)
		for (treblePos <- 1 to 8)
			assertEquals((1 to treblePos).map(m.perSlice).sum, m.getCumulative(treblePos))
		assertEquals(m.perSlice.values.sum, m.total)
	}

	@Test def cumulativeMusicCanStartPartWayDownTheLead(): Unit =
	{
		val m = music(lessness.filter(_.placeOf(1)>=7))
		assertEquals(Set(7,8), m.perSlice.keySet)
		assertEquals(m.perSlice(7)+m.perSlice(8), m.total)
	}
}
