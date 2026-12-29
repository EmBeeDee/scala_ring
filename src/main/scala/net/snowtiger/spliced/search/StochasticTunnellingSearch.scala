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
 * The temperature is limited, because an overheated search wanders off to compositions so much worse than the best that
 * their transformed energies are all equal in double precision. Every move is then accepted, and it never gets back.
 * <p>
 * Cooling cannot bring the average down if the search is stuck in a local optimum worse than the best composition, and
 * would freeze it there. So if the energy stays the same for too many moves, the search reheats and returns to the best.
 * <p>
 * <b>Not recommended for spliced compositions: prefer one long run of simulated annealing.</b> The attempts so far:
 * <ul>
 * <li>With the paper's rule for beta, the search overheats and gets lost among very false compositions.</li>
 * <li>With the rule reversed, it froze in local optima, which the reheating cures.</li>
 * <li>It could still overheat and get lost, as JaddLongLength showed, which the temperature limit cures. But that keeps
 * it so close to the best that the flattening has almost no effect: it is simulated annealing in all but name, and
 * short tests on JaddLongLength found it no better.</li>
 * <li>Stronger flattening gets lost even with the limit. Flattening only the falseness penalty, in a simulated
 * annealing search, was also clearly worse than leaving the score alone.</li>
 * </ul>
 * Tunnelling suits landscapes where good solutions are separated by high, narrow barriers. Here falseness seems to be
 * less a barrier than the slope which guides the search: the vast majority of compositions are very false, and once
 * the penalty is flattened there is little to lead the search back to the few which are nearly true.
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
	val maxTemperature = 40.0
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
		var beta = minBeta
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
				beta = minBeta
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
		if (averageTunnelE>tunnellingThreshold) beta*betaFactor else math.max(beta/betaFactor, minBeta)

	/** The transformed energy has slope gamma at the best composition, so beta*gamma is the inverse temperature there */
	def minBeta = 1/(gamma*maxTemperature)

}
