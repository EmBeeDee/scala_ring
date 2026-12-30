package net.snowtiger.spliced.atw.anneal

import java.util.SplittableRandom

/**
 * Looks for a complete set of methods by keeping a method in place for every letter throughout, whether or not they are true
 * together, and changing one at a time. The energy is the number of clashes less the value of the music, where a clash is
 * any mark shared by two methods (see MethodOption). A set with no clashes is a true composition with every lead different.
 *
 * @param rotation the rotation of the composition whose music counts
 * @param musicWeight how much one point of music is worth against one clash
 * @author mark
 */
class ClashAnnealer(tables: MethodTables, weights: MusicWeights, rotation: Int, musicWeight: Double, random: SplittableRandom)
{
	import ClashAnnealer._

	private val nMethods = tables.nMethods
	private val music = tables.options.map(_.map(m=> musicWeight*m.value(weights, rotation))).toArray
	private val marks = tables.options.map(_.map(_.marks)).toArray
	private val starts = tables.options.map(_.map(_.start)).toArray
	private val movable = (0 until nMethods).filter(tables.options(_).length>1).toArray

	/** One bit for each method now using each mark. */
	private val owners = new Array[Int](tables.nMarks)
	private val startCounts = new Array[Int](tables.nStarts)
	private val current = Array.tabulate(nMethods)(i=> random.nextInt(tables.options(i).length))
	for (i <- 0 until nMethods)
		change(i, current(i), 1)
	private var clashes = countAllClashes

	def nClashes = clashes
	def chosen: Vector[MethodOption] = tables.options.zip(current).map(p=> p._1(p._2))

	private def countAllClashes: Int =
	{
		val pairs = (0 until nMethods).map(i=> countShared(i, marks(i)(current(i)), Int.MaxValue)).sum/2
		pairs+StartPenalty*startCounts.map(n=> math.max(0, n-MethodTables.MaxSameStart)).sum
	}

	/** Puts a method in place if n is 1, or takes it away if n is -1. */
	private def change(i: Int, option: Int, n: Int): Unit =
	{
		val ms = marks(i)(option)
		val bit = 1<<i
		var k = 0
		while (k<ms.length)
		{
			owners(ms(k))^= bit
			k+= 1
		}
		startCounts(starts(i)(option))+= n
	}

	/** Counts the marks shared with methods in positions other than i, giving up once past the limit. This is where the time goes. */
	private def countShared(i: Int, ms: Array[Int], limit: Int): Int =
	{
		val others = ~(1<<i)
		var n = 0
		var k = 0
		// Checking against the limit only every four marks is quicker; the number of marks is a multiple of four
		while (k<ms.length && n<=limit)
		{
			n+= Integer.bitCount(owners(ms(k))&others)+Integer.bitCount(owners(ms(k+1))&others)+
					Integer.bitCount(owners(ms(k+2))&others)+Integer.bitCount(owners(ms(k+3))&others)
			k+= 4
		}
		n
	}

	private def countClashes(i: Int, option: Int, limit: Int): Int =
	{
		val start = starts(i)(option)
		val sameStart = startCounts(start)-(if (starts(i)(current(i))==start) 1 else 0)
		val penalty = if (sameStart>=MethodTables.MaxSameStart) StartPenalty else 0
		penalty+countShared(i, marks(i)(option), limit-penalty)
	}

	/** Half the moves are to any method, and half to one close by in the tables, which will often start in the same way. */
	private def chooseOption(i: Int): Int =
	{
		val size = marks(i).length
		if (random.nextInt(2)==0)
			random.nextInt(size)
		else
		{
			val reach = 1<<(1+random.nextInt(MaxReachBits))
			math.floorMod(current(i)+random.nextInt(2*reach+1)-reach, size)
		}
	}

	/**
	 * Cools from one temperature to the other over the given number of moves, carrying on from wherever the last call finished.
	 *
	 * @param onComplete called with each complete set of methods found whose music is better than any other in this call
	 * @param stop checked every few thousand moves
	 */
	def anneal(moves: Long, hot: Double, cold: Double, stop: ()=>Boolean)(onComplete: Vector[MethodOption]=>Unit): Unit =
	{
		var bestMusic = Double.NegativeInfinity
		var temperature = hot
		// The clashes of the method now in each position, or -1 if not counted since the last change
		val known = Array.fill(nMethods)(-1)
		var move = 0L
		var running = movable.nonEmpty
		while (running && move<moves)
		{
			if (move%MovesPerCheck==0)
			{
				temperature = hot*math.pow(cold/hot, move.toDouble/moves)
				running = !stop()
			}
			val i = movable(random.nextInt(movable.length))
			val option = chooseOption(i)
			if (option!=current(i))
			{
				if (known(i)<0)
					known(i) = countClashes(i, current(i), Int.MaxValue)
				// Working out how many clashes would be accepted before counting them means the count can stop early
				val limit = math.floor(known(i)+music(i)(option)-music(i)(current(i))-temperature*math.log(1-random.nextDouble())).toInt
				val count = if (limit<0) Int.MaxValue else countClashes(i, option, limit)
				if (count<=limit)
				{
					change(i, current(i), -1)
					change(i, option, 1)
					clashes+= count-known(i)
					current(i) = option
					java.util.Arrays.fill(known, -1)
					if (clashes==0)
					{
						val total = (0 until nMethods).map(p=> music(p)(current(p))).sum
						if (total>bestMusic)
						{
							bestMusic = total
							onComplete(chosen)
						}
					}
				}
			}
			move+= 1
		}
	}
}

object ClashAnnealer
{
	/** The number of clashes counted for each method over the limit on methods starting the same way. */
	private val StartPenalty = 4
	private val MaxReachBits = 9
	private val MovesPerCheck = 16384
}
