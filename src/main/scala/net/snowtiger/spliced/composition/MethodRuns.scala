package net.snowtiger.spliced.composition

import net.snowtiger.ringing.NamedMethod
import net.snowtiger.spliced.tables.Node

/**
 * The runs of consecutive leads of one method in a composition, kept so that a replacement for one of the nodes can be scored
 * by looking only at the leads around it. The composition is not expected to change; one with different nodes needs new runs.
 *
 * Nothing is worked out until it is needed, since many searches don't score the longest run.
 *
 * @author mark
 */
class MethodRuns(nodes: Array[Node], nparts: Int)
{
	import MethodRuns._

	private lazy val leads: Array[NamedMethod] = nodes.flatMap(_.methods)
	/** The position of the first lead of each node, and then the number of leads */
	private lazy val nodeStarts: Array[Int] = nodes.scanLeft(0)(_+_.methods.size)
	/** For each lead, the length of the run which ends there, and of the one which starts there */
	private lazy val runTo = runLengths(leads)
	private lazy val runFrom = runLengths(leads.reverse).reverse
	/** For each lead, the longest run amongst the leads up to and including it, and amongst those from it onwards */
	private lazy val longestTo = runTo.scanLeft(0)(math.max).tail
	private lazy val longestFrom = runFrom.scanRight(0)(math.max).init

	lazy val longest: Int = longestRun(nodes, nparts)

	/** The longest run there would be with the given node at position i. Called for every move of a search. */
	def longestWith(node: Node, i: Int): Int =
		if (nparts>1)
			longestRun(nodes.updated(i, node), nparts)
		else
		{
			val start = nodeStarts(i)
			val end = nodeStarts(i+1)
			var best = 0
			var run = 0
			var method: NamedMethod = null
			if (start>0)
			{
				best = longestTo(start-1)
				run = runTo(start-1)
				method = leads(start-1)
			}
			var methods = node.methods
			while (methods.nonEmpty)
			{
				if (isSame(methods.head, method)) run+= 1 else run = 1
				if (run>best) best = run
				method = methods.head
				methods = methods.tail
			}
			if (end<leads.length)
			{
				best = math.max(best, longestFrom(end))
				if (isSame(leads(end), method))
					best = math.max(best, run+runFrom(end))
			}
			noneIfSingle(best)
		}
}

object MethodRuns
{
	/**
	 * In a multi-part composition the run at the start is counted again after the end, as it will be rung there.
	 * If no method is rung for two leads together, the answer is zero.
	 */
	def longestRun(nodes: Iterable[Node], nparts: Int): Int =
	{
		val leads = nodes.iterator.flatMap(_.methods).toArray
		val startRun = if (nparts>1) leads.takeWhile(isSame(_, leads.head)) else Array[NamedMethod]()
		noneIfSingle(runLengths(leads ++ startRun).max)
	}

	private def noneIfSingle(longest: Int) = if (longest>1) longest else 0

	private def runLengths(leads: Array[NamedMethod]): Array[Int] =
	{
		val lengths = new Array[Int](leads.length)
		var i = 0
		while (i<leads.length)
		{
			lengths(i) = if (i>0 && isSame(leads(i), leads(i-1))) lengths(i-1)+1 else 1
			i+= 1
		}
		lengths
	}

	/** Method equality compares the place notation, which is slow for different methods which start alike. Their hash codes are cached. */
	private def isSame(a: NamedMethod, b: NamedMethod) =
		(a eq b) || (a!=null && b!=null && a.hashCode==b.hashCode && a==b)
}
