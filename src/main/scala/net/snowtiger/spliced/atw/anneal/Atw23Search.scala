package net.snowtiger.spliced.atw.anneal

import java.util.SplittableRandom
import java.util.concurrent.atomic.AtomicInteger

import scala.util.Random

/**
 * Finds methods for a one-part composition of 23-spliced surprise major, all the work with every lead different, given its plan.
 * Annealing comes first, to find complete compositions from nothing, and then the best of them are improved.
 * The methods of each composition are printed as it is found, if no other so far is at least as good in all of method music,
 * music and 5678s. AtwComposition can read them back, given the plan.
 *
 * @author mark
 */
class Atw23Search(tables: MethodTables, weights: MusicWeights, nThreads: Int, seed: Long)
{
	import Atw23Search._

	private var kept = List[(AtwScore,Vector[MethodOption])]()
	/** The compositions found so far, leaving out any beaten by another in every way, with the best for the weights first. */
	def best: List[(AtwScore,Vector[MethodOption])] = synchronized { kept }

	private val startTime = System.currentTimeMillis()
	private def log(message: String): Unit = println("%7.1fs %s".format((System.currentTimeMillis()-startTime)/1000.0, message))

	/** The rotations with most music on average over all the methods in the tables, which are the ones worth aiming for. */
	private[anneal] val bestRotations: Vector[Int] =
	{
		def average(rotation: Int) = tables.options.map(ms=> ms.map(m=> m.total(rotation)+m.r5678(rotation)).sum.toDouble/ms.length).sum
		(0 until tables.nRotations).sortBy(r=> -average(r)).take(RotationsToTry).toVector
	}

	private def record(chosen: Vector[MethodOption]): Unit = synchronized {
		val score = tables.score(chosen, weights)
		if (!kept.exists(p=> asGood(p._1, score)))
		{
			val composition = tables.composition(chosen)
			assert(composition.isProved, "Not true, or not all the work, or a lead repeated:\n"+composition)
			kept = ((score, chosen)::kept.filterNot(p=> asGood(score, p._1))).sortBy(p=> -weights.value(p._1))
			log("FOUND "+score+" "+composition.halfLeads)
		}
	}

	private def asGood(a: AtwScore, b: AtwScore) =
		a.methodMusic>=b.methodMusic && a.music.total>=b.music.total && a.music.r5678>=b.music.r5678

	def anneal(seconds: Int, moves: Long): Unit =
	{
		val runs = new AtomicInteger
		inThreads(seconds){(thread, stop)=>
			val random = new SplittableRandom(seed*1000+thread)
			while (!stop())
			{
				val run = runs.getAndIncrement()
				val rotation = bestRotations(run%bestRotations.size)
				val annealer = new ClashAnnealer(tables, weights, rotation, ClashMusicWeights(run%ClashMusicWeights.size), random)
				annealer.anneal(moves, Hot, Cold, stop)(record)
				log("Run "+run+" cooled with "+annealer.nClashes+" clashes, "+tables.score(annealer.chosen, weights))
				for (reheat <- 1 to Reheats; if !stop())
				{
					annealer.anneal(moves/5, Reheat, Cold, stop)(record)
					log("Run "+run+" reheat "+reheat+" cooled with "+annealer.nClashes+" clashes, "+tables.score(annealer.chosen, weights))
				}
			}
		}
	}

	/** Each thread starts from the best composition for its own balance between the methods and the composition. */
	def improve(seconds: Int): Unit =
		if (best.nonEmpty)
			inThreads(seconds){(thread, stop)=>
				val balance = weights.copy(methodMusic = weights.methodMusic*MethodMusicBalances(thread%MethodMusicBalances.size))
				val start = best.map(_._2).maxBy(chosen=> balance.value(tables.score(chosen, balance)))
				new CompositionImprover(tables, balance, new Random(seed*1000+thread)).improve(start, stop)(record)
			}

	/** Runs the same task in every thread, passing the number of the thread and a function saying when time is up. */
	private def inThreads(seconds: Int)(task: (Int, ()=>Boolean)=>Unit): Unit =
	{
		val end = System.currentTimeMillis()+seconds*1000L
		val threads = (0 until nThreads).map(n=> new Thread(()=> task(n, ()=> System.currentTimeMillis()>end)))
		threads.foreach(_.start())
		threads.foreach(_.join())
	}
}

object Atw23Search
{
	private val Hot = 0.95
	private val Reheat = 0.6
	private val Cold = 0.3
	private val Reheats = 4
	private val RotationsToTry = 6
	/** How much a point of music is worth against one clash; successive runs take these in turn. */
	private val ClashMusicWeights = Vector(0.05, 0.1, 0.15)
	private val MethodMusicBalances = Vector(1.0, 0.5, 3.0)

	val plan = AtwPlan.MythicalBeasts
	//val plan = AtwPlan.WholeCourses

	/** Methods which must be used, by letter, given as half a lead. */
	val forced = Map('L' -> "-38-14-56-16-12-58-14-58")	// Lessness
	//val forced = Map[Char,String]()

	val weights = MusicWeights(methodMusic = 0.1, total = 1, r5678 = 1)
	val nThreads = Runtime.getRuntime.availableProcessors()/2
	val annealMinutes = 60
	val improveMinutes = 10
	/** Moves in the first cooling of each run. Longer runs find complete compositions more often; this many takes about four minutes. */
	val moves = 350000000L

	/** Run with a heap of about 7GB. */
	def main(args: Array[String]): Unit =
	{
		println(plan.description)
		val tables = MethodTables.build(plan, forced)
		println("Methods in tables: "+tables.size)
		val search = new Atw23Search(tables, weights, nThreads, System.currentTimeMillis())
		search.anneal(annealMinutes*60, moves)
		search.improve(improveMinutes*60)
		for ((score, chosen) <- search.best)
			println("\nMethod music "+score.methodMusic+": "+tables.composition(chosen))
	}
}
