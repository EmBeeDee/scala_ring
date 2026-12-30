package net.snowtiger.spliced.composition

import net.snowtiger.ringing.{NamedMethod, Row}

/**
 * The work in some leads, as positions in the arrays of a WorkCount: a method for each lead, and a combination of method,
 * bell and place bell for each working bell of each lead. The combinations are in ascending order.
 */
class Work(val methods: Array[Int], val placeBells: Array[Int])

object Work
{
	val None = new Work(Array(), Array())
}

/**
 * Numbers the methods, and the combinations of method, bell and place bell, so they can be counted in arrays.
 * For treble-dominated methods only.
 */
class WorkIndex(val methods: List[NamedMethod])
{
	private val methodNumbers = methods.zipWithIndex.toMap
	val nWorkingBells = methods.head.nbells-1
	val nPlaceBells = nWorkingBells*nWorkingBells

	def apply(method: NamedMethod): Option[Int] = methodNumbers.get(method)

	def work(leads: List[(Row, NamedMethod)]) =
	{
		def placeBells(lh: Row, method: NamedMethod) =
			(0 until nWorkingBells).map{ (i)=> methodNumbers(method)*nPlaceBells + (lh.bellAt(i+2)-2)*nWorkingBells + i }
		new Work(leads.map{ case (_, method)=> methodNumbers(method) }.toArray, leads.flatMap{ case (lh, method)=> placeBells(lh, method) }.sorted.toArray)
	}

	def emptyCount = new WorkCount(this, new Array[Int](methods.size), new Array[Int](methods.size*nPlaceBells), Work.None, Work.None, 0)
}

/**
 * Immutable counts of the leads of each method, and how many times each bell rings each place bell of each method.
 *
 * The place bell counts are given as those of an earlier WorkCount, and the work which has since been replaced. A search
 * rejects nearly every composition it tries, so its own copy of the counts is only made if there is another replacement.
 *
 * @author mark
 */
class WorkCount(index: WorkIndex, methodCounts: Array[Int], earlierPlaceBellCounts: Array[Int], oldWork: Work, newWork: Work, val atwScore: Int)
{
	private lazy val placeBellCounts: Array[Int] =
	{
		val counts = earlierPlaceBellCounts.clone()
		newWork.placeBells.foreach(counts(_)+= 1)
		oldWork.placeBells.foreach(counts(_)-= 1)
		counts
	}

	def nLeads(method: NamedMethod): Int = index(method).map(methodCounts(_)).getOrElse(0)

	/** The number of leads of each method used, without saying which is which */
	def leadsPerMethodUsed: Array[Int] = methodCounts.filter(_>0)

	def methodsUsed: Set[NamedMethod] = index.methods.filter(nLeads(_)>0).toSet

	def isAtw = atwScore==methodsUsed.size*index.nPlaceBells

	def +(work: Work): WorkCount = replace(Work.None, work)

	def replace(oldWork: Work, newWork: Work): WorkCount =
	{
		val newMethodCounts = methodCounts.clone()
		var i = 0
		while (i<newWork.methods.length)
		{
			newMethodCounts(newWork.methods(i))+= 1
			i+= 1
		}
		i = 0
		while (i<oldWork.methods.length)
		{
			newMethodCounts(oldWork.methods(i))-= 1
			i+= 1
		}
		new WorkCount(index, newMethodCounts, placeBellCounts, oldWork, newWork, atwScore + atwGain(oldWork.placeBells, newWork.placeBells))
	}

	/**
	 * Goes through both sets of place bells together, in order, to find those which are gained or lost altogether.
	 * Uses while loops because this is called for every move of a search.
	 */
	private def atwGain(oldPlaceBells: Array[Int], newPlaceBells: Array[Int]): Int =
	{
		var gain = 0
		var i = 0
		var j = 0
		while (i<oldPlaceBells.length || j<newPlaceBells.length)
		{
			val placeBell = if (j==newPlaceBells.length || (i<oldPlaceBells.length && oldPlaceBells(i)<newPlaceBells(j))) oldPlaceBells(i) else newPlaceBells(j)
			val before = placeBellCounts(placeBell)
			var after = before
			while (i<oldPlaceBells.length && oldPlaceBells(i)==placeBell)
			{
				after-= 1
				i+= 1
			}
			while (j<newPlaceBells.length && newPlaceBells(j)==placeBell)
			{
				after+= 1
				j+= 1
			}
			if (before==0 && after>0)
				gain+= 1
			else if (before>0 && after==0)
				gain-= 1
		}
		gain
	}
}
