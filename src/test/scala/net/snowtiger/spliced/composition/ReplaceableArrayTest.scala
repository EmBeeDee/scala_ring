package net.snowtiger.spliced.composition

import org.junit.Assert._
import org.junit.Test

class ReplaceableArrayTest
{
	import ReplaceableArrayTest._

	@Test def binarySummedArrayTotalsEveryElementInOrder(): Unit =
		for (size <- 1 to 33)
		{
			val elements = Array.tabulate(size)((i)=> Joined(List(i)))
			val summed = new BinarySummedArray[Joined](elements)
			assertEquals(elements.toList.flatMap(_.items), summed.getTotal.items)
			for (i <- 0 until size)
			{
				val replacement = Joined(List(100+i))
				elements(i) = replacement
				summed.replace(i, replacement)
				assertEquals("Size "+size+", replacing "+i, elements.toList.flatMap(_.items), summed.getTotal.items)
			}
		}

	@Test def fastReplacingArrayTotalsEveryElement(): Unit =
		for (size <- 1 to 33)
		{
			val elements = Array.tabulate(size)((i)=> Number(i))
			val summed = new FastReplacingArray[Number](elements.clone)
			assertEquals(elements.map(_.n).sum, summed.getTotal.n)
			for (i <- 0 until size)
			{
				elements(i) = Number(100*i+7)
				summed.replace(i, elements(i))
				assertEquals("Size "+size+", replacing "+i, elements.map(_.n).sum, summed.getTotal.n)
			}
		}
}

object ReplaceableArrayTest
{
	/** Joins lists instead of adding numbers, so that a missing, repeated or misplaced element always shows up */
	case class Joined(items: List[Int]) extends Addable[Joined]
	{
		def +(other: Joined) = Joined(items ++ other.items)
	}

	case class Number(n: Int) extends Subtractable[Number]
	{
		def +(other: Number) = Number(n+other.n)
		def -(other: Number) = Number(n-other.n)
	}
}
