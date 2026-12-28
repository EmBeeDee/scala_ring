package net.snowtiger.spliced.search

import net.snowtiger.spliced.composition.Composition

import scala.collection.immutable.TreeSet
import scala.util.Random

/**
 * Stochastic tunnelling, from "A Stochastic Tunneling Approach for Global Minimization of Complex Potential Energy
 * Landscapes", W. Wenzel and K. Hamacher, Phys. Rev. Lett. 82, 3003 (1999), https://arxiv.org/abs/physics/9903008.
 * <p>
 * Moves are accepted or rejected on a transformed energy, 1-exp(-gamma*(e-bestE)), instead of the energy itself. This is
 * zero at the best composition found so far, and flattens out towards one for much worse compositions. High barriers
 * (for example, falseness) therefore cost little more to cross than moderate ones.
 * <p>
 * There is no cooling schedule. The inverse temperature beta is adjusted to hold the average transformed energy at
 * a threshold, which balances local search near the best composition against tunnelling away from it. The paper says to
 * reduce beta when the average is above the threshold, but that drives the average further away; here beta is increased.
 * <p>
 * Cooling cannot bring the average down if the search is stuck in a local optimum worse than the best composition, and
 * would freeze it there. So if the energy stays the same for too many moves, the search reheats and returns to the best.
 *
 * @author mark
 * @param gamma Sets the scale of the flattening: energies more than a few multiples of 1/gamma above the best look alike.
 *              Depends on the size of the score differences between compositions.
 */
class StochasticTunnellingSearch(searchDef: SearchDefinition, maxMoves: Int, gamma: Double) extends SearchBase(searchDef)
{
	def this(searchDef: SearchDefinition) = this(searchDef, 10000000, 1.0/2000)

	val tunnellingThreshold = 0.03
	val movesPerBetaChange = 100
	val betaFactor = 1.1
	val movesBeforeReheat = 5000
	/** In units of score, for compositions close to the best */
	val reheatTemperature = 40.0
	val movesPerProgressReport = 1000000

	def varyCompsUntilScoreMaximized(sortedSeeds: TreeSet[Composition])
	{
		val seedComp = sortedSeeds.head
		out.println("Seeding from: "+seedComp)
		highestMusicComp = seedComp
		highestMusic = seedComp.music
		search(seedComp, maxMoves)
	}

	def search(comp: Composition, kMax: Int) =
	{
		var state = comp
		var e = energy(state)
		var best = comp
		var bestE = e
		var beta = 1.0
		var tunnelTotal = 0.0
		var movesAtSameEnergy = 0
		for (k <- 1 to kMax)
		{
			movesAtSameEnergy+= 1
			for (newState <- randomMoveAllowFalse(state, 0))
			{
				val newE = energy(newState)
				if (acceptMove(tunnelEnergy(e, bestE), tunnelEnergy(newE, bestE), beta))
				{
					if (newE != e)
						movesAtSameEnergy = 0
					state = newState
					e = newE
					if (newE < bestE)
					{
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
			tunnelTotal+= tunnelEnergy(e, bestE)
			if (k%movesPerBetaChange==0)
			{
				beta = adjustBeta(beta, tunnelTotal/movesPerBetaChange)
				tunnelTotal = 0.0
			}
			if (movesAtSameEnergy>=movesBeforeReheat)
			{
				state = best
				e = bestE
				beta = reheatedBeta
				movesAtSameEnergy = 0
			}
			if (k%movesPerProgressReport==0)
				out.println("Best after "+k+" moves: "+best)
		}
		best
	}

	def energy(comp: Composition) = -comp.score

	/** Zero at the best energy, approaching one far above it, and negative for a new best */
	def tunnelEnergy(e: Int, bestE: Int): Double = 1-math.exp(-gamma*(e-bestE))

	def acceptMove(tunnelE: Double, newTunnelE: Double, beta: Double) =
		newTunnelE<=tunnelE || math.exp(beta*(tunnelE-newTunnelE)) > Random.nextDouble()

	/** Cools when the search is mostly tunnelling, and heats when it is stuck close to the best composition */
	def adjustBeta(beta: Double, averageTunnelE: Double) =
		if (averageTunnelE>tunnellingThreshold) beta*betaFactor else beta/betaFactor

	/** The transformed energy has slope gamma at the best composition, so beta*gamma is the inverse temperature there */
	def reheatedBeta = 1/(gamma*reheatTemperature)

}
