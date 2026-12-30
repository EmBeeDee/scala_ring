package net.snowtiger.spliced.search

import net.snowtiger.spliced.composition.Composition

import scala.collection.immutable.TreeSet
import scala.util.Random

/**
 * @author mark
 */

class SimulatedAnnealingSearch(searchDef: SearchDefinition) extends SearchBase(searchDef)
{
	/** Called after every move with the number of moves so far, the temperature, the current composition and the best one */
	type Progress = (Int, Double, Composition, Composition) => Unit

	val quiet: Progress = (_, _, _, _) => ()

	val annealingMoves = 1000000000
	val progressReports = 250

	def varyCompsUntilScoreMaximized(sortedSeeds: TreeSet[Composition])
	{
		val seedComp = sortedSeeds.head
		out.println("Seeding from: "+seedComp)
		highestMusicComp = seedComp
		highestMusic = seedComp.music
		search(seedComp, annealingMoves, logEvery(annealingMoves/progressReports))
	}

	/**
	 * The best score hardly moves while the search is hot, so the current score is shown too.
	 * The speed covers only the moves since the previous report, so that a slowdown part-way through is visible.
	 */
	def logEvery(moves: Int): Progress =
	{
		var lastReport = System.nanoTime()
		(k, t, current, best) =>
			if (k%moves==0)
			{
				val now = System.nanoTime()
				val movesPerSecond = moves*1e9/(now-lastReport)
				lastReport = now
				out.println(f"$k%,d moves, temperature $t%.1f, $movesPerSecond%,.0f moves per second, now ${current.score} F(${current.falseScore}), best $best")
			}
	}

	/** Silent unless given a progress function, so that searches which call this repeatedly can do their own logging */
	def search(comp: Composition, kMax: Int, progress: Progress = quiet) =
	{
		//def temperature(k: Int) = 4*(kMax - k).toDouble/kMax
		def temperature(k: Int) = 40*(kMax - k).toDouble/kMax

		var k = 0
		//var state: Composition = new FastComp(comp)
		var state = comp
		var e = energy(state)
		var best = comp
		var bestE = e
		while (k < kMax)
		{
			val t = temperature(k)
			//val newTry = randomMove(state, 0)
			val newTry = randomMoveAllowFalse(state, 0)
			if (newTry.isDefined)
			{
				val newState = newTry.get
				val newE = energy(newState)
				if (acceptMove(e, newE, t))
				{
					state = newState
					e = newE
					if (newE < bestE)
					{
						//out.println("New best: "+state)
						best = newState.toImmutableComp
						bestE = newE
					}
					keepBest(newState)
				}
				else
				{
					newState.undoLastReplace()
				}
			}
			k+= 1
			progress(k, t, state, best)
		}
		best
	}

	def energy(comp: Composition) = -comp.score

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

}