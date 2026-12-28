package net.snowtiger.spliced.atw3part

import net.snowtiger.ringing.Perm
import net.snowtiger.spliced.atw3part.Constants._

import scala.collection.BitSet
import scala.util.Random

/**
 * Finds unlinked courses that could give ATW
 * @author mark
 */
object AnnealingAtwFinder3Part
{
	val partEnd = Perm("13425678")
	val lengthTarget = 5088
	val methods = List(lessness, london, yorkshire, cambridge, superlative, bristol, cornwall)
	val tables = new Tables(lengthTarget, methods, partEnd, 4, false, None, true, true)


	/** 1/n chance of empty node being picked */
	val EMPTY_CHANCE = 10

	val nodesByCO = tables.nodeMap.toList.map(p=> Tuple2(p._1.coursingOrder, p._2)).groupBy(_._1).
			view.mapValues(_.flatMap(_._2).toVector).toMap

	val cos = nodesByCO.keys.toVector

	val N = cos.size

	val emptyNodes = nodesByCO.keySet.map(co=> Tuple2(co,
		new Node(null, nodesByCO(co).head.start, null, false, Nil, BitSet(), BitSet(), BitSet(), 0))).toMap

	def main(args: Array[String]): Unit = {
		val seed = UnlinkedTouch(cos.map(emptyNodes), Vector.fill(N)(0), 0, 0, tables)
		val best = search(seed, 400000000)
		println("Best: "+best)
	}

	def search(comp: UnlinkedTouch, kMax: Int) =
	{
		//def temperature(k: Int) = 4*(kMax - k).toDouble/kMax
		def temperature(k: Int) = 1*(kMax - k).toDouble/kMax

		var k = 0
		var state = comp
		var e = energy(state)
		var best = comp
		var bestE = e
		while (k < kMax)
		{
			val t = temperature(k)
			val newState = randomMove(state)
			val newE = energy(newState)
			if (acceptMove(e, newE, t))
			{
				state = newState
				e = newE
				if (true && k%100000==0)
					println("New state at k="+k+": "+state)
				if (newE < bestE)
				{
					println("New best: "+state)
					best = newState
					bestE = newE
				}
				//keepBest(newState)
			}
			k+= 1
		}
		best
	}

	def randomMove(comp: UnlinkedTouch): UnlinkedTouch = {
		val i = Random.nextInt(N)
		val co = cos(i)
		val replaceWithEmpty = Random.nextInt(EMPTY_CHANCE)==1
		val newNode = if (replaceWithEmpty) emptyNodes(co) else {
			val available = nodesByCO(co)
			available(Random.nextInt(available.size))
		}
		comp.replace(i, newNode)
	}

	def energy(comp: UnlinkedTouch) = 6*comp.falseCount-comp.atwCount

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