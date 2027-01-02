package net.snowtiger.spliced.atw

import net.snowtiger.spliced.atw.construct._

import scala.util.Random

/**
 * The simulated annealing algorithm applied to the results of a slalactite/stalagmite table build, i.e. running
 * across all possible methods for the composition. Uses fixed splices in natural splice order.
 *
 * <p>Bug fixed by Claude, January 2027. What Mark missed in 2015 is that {@link Composition} is mutable: randomMove()
 * alters it in place and returns the same object, so in anneal() "state" and "newState" were one and the same. When a
 * move was rejected, nothing put the composition back as it was. Every move therefore stuck, good or bad, the
 * temperature had no effect, and the search was a random walk instead of an annealer. "best" was the same object too,
 * so anneal() returned wherever it had ended up, not the best it had found, and tunnel() could never see an improvement.
 *
 * <p>Now a rejected move is undone, and "best" is a copy. A test version of this search with rejected moves undone went
 * on to find a true 23-spliced on the Mythical Beasts plan: see atw/Atw23_search9_peal.txt.
 *
 * <p>Still to beware of: repeated leads. This search only makes sure that the rows are true, and that isn't enough. Two
 * methods can share no rows in the composition, because they are rung to different coursing orders, and yet give a bell
 * exactly the same blue line for a lead. An all the work peal should have 161 different leads, 7 for each of the 23
 * methods, but neither randomMove() nor the energy knows about that. At worst the same method is used for two letters,
 * as nothing prevents that either.
 *
 * <p>It does happen. In one test, four threads completed a true, all the work composition on the Mythical Beasts plan, but
 * only one of them had 161 different leads. Two had between 158 and 160, and the other had Lessness twice, as L and as W,
 * so was really only 22-spliced. Always check what this finds: {@link SolutionOutputter} counts the different leads and
 * lists any repeats, and AtwComposition.isProved in the anneal package insists on all of them. The newer ClashAnnealer
 * counts a shared lead as a clash, just like a false row, so steers away from them as it goes.
 *
 * @author mark
 */
class AtwMethodFinder9(nbells: Int) extends AtwMethodFinder8(nbells)
{
	override def search(searchPositions: Vector[SearchPosition]) =
	{
		val comp = new Composition(searchPositions)
		comp.seedFrom("*** SOLUTION: 840 (147/35,13462578): C0.0/-58-1458-56-16-14-58.36-56.38 (21) C0.4/-56-14-56-38.12-12.58.14-14.58,56-56.14.56-56.38.12-12.58.14-14.58 (60) C0.3/-58-14.56-56.38-12-58.34-16.78 (32) C0.6/-36-16-56-38.12-12.58.16-12.78 (17) C0.1/38-56.14-12-38.12-12.38-34-58 (43) C0.2/56-56.14-12-38-12-38.14-36.58 (52) C1.0/-36-14.56-56.38-14-58.34-36.18 (25) C1.4/-58-1458-12-38-12-58-12-38,-58-1458-12-38.12-12.58-12-38,-58-1458-12-38-12-58.12-12.38,-58-1458-12-38.12-12.58.12-12.38,-58-1458-12-38-12-1258-12-38 (37) C1.3/34-56.14.56-56.38-12-58-12-18 (63) C1.5/58-56.14-56-36-12-58.12-14.78 (49) C1.6/-38-14.56-56.38-14-38.12-12.78,-38-14.56-56.38-14-38-12-78 (55) C1.1/34.56-1458-56-38.14-12.38-12-38,34.56-1458-56-38.14-12.38.12-12.38 (31) C2.0/-36-14.56-56.38-14-58-16-58 (25) C2.1/-56-1458-56-38.12-34.58.36-14.58 (30) C2.3/-36-16.58-56.38-34-58.16-12.38 (14) C2.6/-38-14-56-16-12-1258.34-14.58 (58) C2.5/-58-1458-56-36.14-34.58.16-16.38 (26) C3.0/56.34-14.56-56.38-12-58-12-18 (59) C3.2/-58-1458-56-36-12-58-36-58 (29) C3.1/-36-16-56-16-14-58.12-14.38 (18) C3.5/34.58-16-56-38.14-12.38-16-18 (20) C3.4/-38-16-56-16-12-38.12-12.38,-38-16-56-16-12-38-12-38 (37) C3.6/-56-1458-56-38-12-1258-14-78,-56-1458-56-38.12-12.58-14-78 (39)")
		//tunnel(comp, 2.0, 1.8, 20000000)
		anneal(comp, 2000000000)
	}

	class Composition(searchPositions: Vector[SearchPosition]) extends CompositionState(searchPositions)
	{
		/** The position altered by the last move, and its slices before that move, so that it can be undone. */
		private var lastMoved: Option[(SearchPosition, List[(RowArray, LeadSlice)])] = None

		def seedFrom(solution: String): Unit =
		{
			val methods = new SolutionOutputter(solution).methods.map{_._2.head}
			courses.zip(methods).foreach{(p)=> p._1.descendMethod(p._2)}
		}

		def energy: Int =
		{
			//val mult = sqrt(searchPositions.foldLeft(1.0){ (n,pos)=> n*pos.branchiness(searchPositions)})
			val depths = searchPositions.map{_.depth}
			val finish = 23*8-depths.sum + 16-2*depths.min
			//val music = /*if (finish==0)*/ searchPositions.map{_.methodMusic}.sum /*else 0*/
			//val music = new FinishedComposition(this).bestCompMusic._1.total
			finish //-music// + (200-mult.toInt)
		}

		/** Mutable: alters this composition in place. If the move is then rejected, {@link #undoMove} must be called. */
		def randomMove(): Unit =
		{
			val position = searchPositions(Random.nextInt(searchPositions.size))
			lastMoved = Some((position, position.revSlices))
			position.randomMove(searchPositions)
		}

		/** Puts the composition back as it was before the last move. */
		def undoMove(): Unit =
		{
			lastMoved.foreach{(p)=> p._1.revSlices = p._2}
			lastMoved = None
		}

		/** A separate composition, which is not affected by later moves in this one. The method tables are shared. */
		def copy: Composition =
		{
			new Composition(searchPositions.map{(pos)=>
				val newPos = SearchPosition(pos.root)
				newPos.revSlices = pos.revSlices
				newPos
			})
		}

		override def toString = energy+": "+super.toString
	}

	def tunnel(comp: Composition, baseK: Double, kMult: Double, maxK: Int) =
	{
		var thisK = baseK
		var current = comp
		while (thisK<maxK)
		{
			val intK = thisK.toInt
			val newComp = anneal(current, intK)
			if (newComp.energy < current.energy)
			{
				println("*** Seeding from new best: "+newComp)
				current = newComp
				thisK = baseK
			}
			else
			{
				thisK*= kMult
			}
		}
	}

	/** Returns the best composition found; the one passed in is not altered. */
	def anneal(comp: Composition, kMax: Int): Composition =
	{
		def temperature(k: Int) = 4*(kMax - k).toDouble/kMax
		//def temperature(k: Int) = 40*(kMax - k).toDouble/kMax

		var k = 0
		val state = comp.copy
		var e = state.energy
		var best = comp
		var bestE = e
		println("Seeding from: "+state)
		var time = System.currentTimeMillis()
		var nMoves:Long = 0
		while (k < kMax)
		{
			val t = temperature(k)
			state.randomMove()
			val newE = state.energy
			if (acceptMove(e, newE, t))
			{
				nMoves+= 1
				e = newE
				if (k>0 && k%1000000==0)
				{
					val newT = System.currentTimeMillis()
					val duration = newT-time
					time = newT
					val perfString = " ["+(nMoves*1000/duration)+" moves/s]"
					println("New state at k=" + k + ": " + state + perfString)
				}
				if (newE <= bestE)
				{
					println("New best: "+(new FinishedComposition(state)))
					best = state.copy
					bestE = newE
				}
			}
			else
			{
				state.undoMove()
			}
			k+= 1
		}
		best
	}

	def acceptMove(e: Int, eNew: Int, t: Double) =
	{
		if (eNew<e)
			true
		else
		{
			val p = math.exp( (e-eNew).toDouble/t )
			p > Random.nextDouble()
		}
	}


	def solution(searchPositions: Vector[SearchPosition]): Unit =
	{
	}
}

