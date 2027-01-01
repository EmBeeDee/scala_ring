package net.snowtiger.spliced.atw.anneal

/**
 * Given methods which could fill some empty positions, finds the choice of one for each with the greatest total value where no
 * two share a mark. Compatible methods are held as bitsets, with each position in order of value so that its first remaining
 * method bounds what it can add.
 *
 * @param candidates the methods for each empty position
 * @author mark
 */
class BestRefill(candidates: Array[Array[MethodOption]], value: MethodOption=>Double)
{
	private val nPositions = candidates.length
	private val methods = candidates.flatMap(_.sortBy(m=> -value(m)))
	private val values = methods.map(value)
	private val offsets = candidates.scanLeft(0)(_+_.length)
	private val nWords = (methods.length+63)/64
	private val compatible = buildCompatible()

	private def buildCompatible(): Array[Array[Long]] =
	{
		val users = scala.collection.mutable.LongMap[Array[Long]]()
		for (i <- methods.indices; mark <- methods(i).marks)
			setBit(users.getOrElseUpdate(mark, new Array[Long](nWords)), i)
		val everyMethod = new Array[Long](nWords)
		methods.indices.foreach(setBit(everyMethod, _))
		methods.map{(m)=>
			val result = everyMethod.clone
			for (mark <- m.marks)
			{
				val clashing = users(mark)
				var w = 0
				while (w<nWords)
				{
					result(w)&= ~clashing(w)
					w+= 1
				}
			}
			result
		}
	}

	private def setBit(bits: Array[Long], i: Int): Unit = bits(i>>6)|= 1L<<(i&63)
	private def hasBit(bits: Array[Long], i: Int) = (bits(i>>6)&(1L<<(i&63)))!=0

	private def intersection(a: Array[Long], b: Array[Long]): Array[Long] =
	{
		val result = new Array[Long](nWords)
		var w = 0
		while (w<nWords)
		{
			result(w) = a(w)&b(w)
			w+= 1
		}
		result
	}

	/** The word of the bitset with any methods belonging to other positions masked out. */
	private def wordFor(bits: Array[Long], position: Int, w: Int): Long =
	{
		val from = offsets(position)
		val to = offsets(position+1)
		var word = bits(w)
		if (w==from>>6)
			word&= -1L<<(from&63)
		if (w==to>>6)
			word&= (1L<<(to&63))-1
		word
	}

	private def count(bits: Array[Long], position: Int): Int =
	{
		var n = 0
		var w = offsets(position)>>6
		val last = (offsets(position+1)-1)>>6
		while (w<=last)
		{
			n+= java.lang.Long.bitCount(wordFor(bits, position, w))
			w+= 1
		}
		n
	}

	/** The most valuable method remaining for the position, or -1 if there are none. */
	private def first(bits: Array[Long], position: Int): Int =
	{
		var w = offsets(position)>>6
		val last = (offsets(position+1)-1)>>6
		while (w<=last)
		{
			val word = wordFor(bits, position, w)
			if (word!=0)
				return (w<<6)+java.lang.Long.numberOfTrailingZeros(word)
			w+= 1
		}
		-1
	}

	/** Set if the last search stopped before it had tried everything. */
	var cutShort = false

	/**
	 * Returns the best refill which is worth more than the threshold and which passes the test, if there is one.
	 * The search is exact unless it reaches the maximum number of nodes, when it returns the best found so far.
	 */
	def search(threshold: Double, maxNodes: Int)(isAcceptable: Array[MethodOption]=>Boolean): Option[Array[MethodOption]] =
	{
		var best: Option[Array[MethodOption]] = None
		var bestValue = threshold
		val chosen = new Array[MethodOption](nPositions)
		var nodes = 0
		cutShort = false

		def fill(remaining: Array[Long], total: Double): Unit =
		{
			nodes+= 1
			cutShort|= nodes>maxNodes
			val empty = (0 until nPositions).filter(chosen(_)==null)
			if (empty.isEmpty)
			{
				if (isAcceptable(chosen))
				{
					best = Some(chosen.clone)
					bestValue = total
				}
			}
			else if (!cutShort)
			{
				val firsts = empty.map(first(remaining, _))
				if (!firsts.contains(-1))
				{
					val bound = total+firsts.map(values).sum
					val (position, firstMethod) = empty.zip(firsts).minBy(p=> count(remaining, p._1))
					val others = bound-values(firstMethod)
					var i = firstMethod
					while (i<offsets(position+1) && others+values(i)>bestValue && !cutShort)
					{
						if (hasBit(remaining, i))
						{
							chosen(position) = methods(i)
							fill(intersection(remaining, compatible(i)), total+values(i))
							chosen(position) = null
						}
						i+= 1
					}
				}
			}
		}

		if (candidates.forall(_.nonEmpty))
			fill(Array.fill(nWords)(-1L), 0)
		best
	}
}
