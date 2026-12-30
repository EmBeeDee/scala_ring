package net.snowtiger.spliced.atw.anneal

import scala.util.Random

/**
 * Improves a complete set of methods by repeatedly taking around half of them out and finding the most valuable way to fill
 * the gaps. Slightly worse refills are sometimes accepted, so that it can work its way past a local best.
 *
 * @author mark
 */
class CompositionImprover(tables: MethodTables, weights: MusicWeights, random: Random)
{
	import CompositionImprover._

	/** Adjusted as the search goes on, so that refills are as large as they can be while still being searched exactly. */
	private var nToReplace = StartReplaced

	/** Every complete set of methods which is accepted is passed on; not all of them will be better than the last. */
	def improve(start: Vector[MethodOption], stop: ()=>Boolean)(onComplete: Vector[MethodOption]=>Unit): Unit =
	{
		var current = start
		while (!stop())
			for (next <- refill(current))
			{
				current = next
				onComplete(next)
			}
	}

	def refill(current: Vector[MethodOption]): Option[Vector[MethodOption]] =
	{
		val score = tables.score(current, weights)
		val rotation = if (random.nextInt(6)==0) random.nextInt(tables.nRotations) else score.rotation
		def value(m: MethodOption) = m.value(weights, rotation)

		val nEmpty = math.min(tables.nMethods, nToReplace.toInt+random.nextInt(3))
		val empty = random.shuffle(tables.options.indices.toVector).take(nEmpty)
		val kept = tables.options.indices.toVector.diff(empty)
		val target = weights.value(score)+Temperature*math.log(1-random.nextDouble())-kept.map(i=> value(current(i))).sum

		val used = new Array[Boolean](tables.nMarks)
		for (i <- kept; mark <- current(i).marks)
			used(mark) = true
		val fitting = empty.map(tables.options(_).filterNot(_.marks.exists(used(_))))
		// Leave out any method too poor to reach the target even with the best one in every other position
		val best = fitting.map(ms=> value(ms.maxBy(value)))
		val candidates = fitting.zip(best).map(p=> p._1.filter(m=> best.sum-p._2+value(m)>target)).toArray

		val nCandidates = candidates.map(_.length).sum
		if (nCandidates>MaxCandidates)
		{
			nToReplace = math.max(MinReplaced, nToReplace-0.3)
			None
		}
		else
		{
			val search = new BestRefill(candidates, value)
			def withRefill(refill: Array[MethodOption]) = refill.foldLeft(current)((ms, m)=> ms.updated(m.position, m))
			val found = search.search(target, MaxNodes){(refill)=>
				val next = withRefill(refill)
				next!=current && tables.isComplete(next)
			}.map(withRefill)
			nToReplace = if (search.cutShort) math.max(MinReplaced, nToReplace-0.3) else math.min(tables.nMethods, nToReplace+0.1)
			found
		}
	}
}

object CompositionImprover
{
	/** The music which might be given up in one refill, in the units of the weights. */
	private val Temperature = 2.0
	private val StartReplaced = 12.0
	private val MinReplaced = 2.0
	private val MaxCandidates = 5000
	private val MaxNodes = 50000
}
