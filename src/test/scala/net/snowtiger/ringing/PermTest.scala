package net.snowtiger.ringing

import org.junit.Assert._
import org.junit.Test

class PermTest
{
	private val allPermsOfFour = Row.generateAll(4).map(_.toPerm)
	private val identity = Perm("1234")

	@Test def permuteByPermutesBellsNotPlaces(): Unit =
	{
		assertEquals(Perm("4312"), Perm("4231").permuteBy(Perm("2314")))
		assertEquals(Perm("2341"), Perm("2314").permuteBy(Perm("4231")))
	}

	@Test def permuteByIdentityChangesNothing(): Unit =
		for (p <- allPermsOfFour)
		{
			assertEquals(p, p.permuteBy(identity))
			assertEquals(p, identity.permuteBy(p))
		}

	@Test def permuteByInverseGivesIdentity(): Unit =
		for (p <- allPermsOfFour)
		{
			assertEquals(identity, p.permuteBy(p.inverse))
			assertEquals(identity, p.inverse.permuteBy(p))
		}

	@Test(expected = classOf[AssertionError]) def permuteByRejectsDifferentSizes(): Unit =
		Perm("123").permuteBy(identity)

	@Test def selfInverse(): Unit =
	{
		assertTrue(identity.isSelfInverse)
		assertTrue(Perm("2143").isSelfInverse)
		assertFalse(Perm("2314").isSelfInverse)
	}

	@Test def orderIsNumberOfApplicationsToReachIdentity(): Unit =
	{
		assertEquals(1, identity.order)
		assertEquals(2, Perm("2143").order)
		assertEquals(3, Perm("2314").order)
		assertEquals(6, Perm("21453").order)
		assertEquals(7, Perm("13527486").order)
	}

	@Test def multiplyAppliesPermRepeatedly(): Unit =
	{
		assertEquals(Perm("123"), Perm("231")*0)
		assertEquals(Perm("231"), Perm("231")*1)
		assertEquals(Perm("312"), Perm("231")*2)
		assertEquals(Perm("123"), Perm("231")*3)
	}

	@Test def multiplyByNegativeAppliesInverse(): Unit =
	{
		assertEquals(Perm("312"), Perm("231")* -1)
		assertEquals(Perm("231"), Perm("231")* -2)
	}

	@Test def generateGroupStartsWithIdentity(): Unit =
		assertEquals(List(Perm("123"), Perm("231"), Perm("312")), Perm("231").generateGroup)

	@Test def generateGroupFromRow(): Unit =
		assertEquals(List(Row("132"), Row("213"), Row("321")), Perm("231").generateGroupFrom(Row("132")))
}
