package net.snowtiger.spliced.composition

import net.snowtiger.ringing.NamedMethod
import net.snowtiger.spliced.tables.{EmptyNode, Node}
import net.snowtiger.spliced.tables.TablesTest.{PealCalling, buildTables}
import org.junit.Assert._
import org.junit.Test

import scala.util.Random

class MethodRunsTest
{
	import MethodRunsTest._

	private val tables = buildTables(PealCalling)
	private val allNodes = tables.nodeAlternatives.values.flatten.toArray
	private val random = new Random(1)

	private def randomNode() = allNodes(random.nextInt(allNodes.length))

	private def checkEveryNode(nodes: Array[Node]): Unit =
		for (nparts <- List(1, 3))
		{
			val runs = new MethodRuns(nodes, nparts)
			assertEquals(simplestLongestRun(nodes, nparts), runs.longest)
			for (i <- nodes.indices; node <- allNodes)
				assertEquals(simplestLongestRun(nodes.updated(i, node), nparts), runs.longestWith(node, i))
		}

	@Test def sameAsGoingThroughEveryLead(): Unit =
		for (size <- 1 to 12)
			checkEveryNode(Array.fill(size)(randomNode()))

	/** These join up to make runs over several nodes, and right round the composition */
	@Test def nodesOfOneMethod(): Unit =
	{
		val ofOneMethod = allNodes.filter(_.methodsUsed.size==1)
		assertEquals(2, ofOneMethod.map(_.methodsUsed).toSet.size)
		for (size <- 1 to 12)
			checkEveryNode(Array.fill(size)(ofOneMethod(random.nextInt(ofOneMethod.length))))
		checkEveryNode(Array.fill(5)(ofOneMethod.head))
	}

	@Test def nodesWithoutLeads(): Unit =
	{
		val nodes = Array.fill(4)(randomNode())
		for (i <- 0 to nodes.length)
			checkEveryNode(nodes.patch(i, List(EmptyNode(nodes.head)), 0))
	}
}

object MethodRunsTest
{
	/** As Composition used to work it out */
	def simplestLongestRun(nodes: Seq[Node], nparts: Int): Int =
	{
		val methodList: List[NamedMethod] = nodes.toList.flatMap(_.methods)
		var longest = 0
		var current = 1
		var prev = methodList.head
		var tail = methodList.tail
		if (nparts>1)
			tail++= prev::tail.takeWhile(_==prev)
		for (m <- tail)
		{
			if (m==prev)
			{
				current+= 1
				if (current>longest)
					longest = current
			}
			else
				current = 1
			prev = m
		}
		longest
	}
}
