package net.snowtiger.spliced.composition

import net.snowtiger.ringing.{NamedMethod, Row}

/**
 * The work in some leads, as positions in the arrays of a WorkCount: a method for each lead, and a combination of method,
 * bell and place bell for each working bell of each lead.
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
		new Work(leads.map{ case (_, method)=> methodNumbers(method) }.toArray, leads.flatMap{ case (lh, method)=> placeBells(lh, method) }.toArray)
	}

	def emptyCount = new WorkCount(this, new Array[Int](methods.size), new Array[Int](methods.size*nPlaceBells), 0)
}

/**
 * Immutable counts of the leads of each method, and how many times each bell rings each place bell of each method.
 *
 * @author mark
 */
class WorkCount(index: WorkIndex, methodCounts: Array[Int], placeBellCounts: Array[Int], val atwScore: Int)
{
	def nLeads(method: NamedMethod): Int = index(method).map(methodCounts(_)).getOrElse(0)

	def methodsUsed: Set[NamedMethod] = index.methods.filter(nLeads(_)>0).toSet

	def isAtw = atwScore==methodsUsed.size*index.nPlaceBells

	def +(work: Work): WorkCount = replace(Work.None, work)

	/** Uses while loops because this is called for every move of a search */
	def replace(oldWork: Work, newWork: Work): WorkCount =
	{
		val newMethodCounts = methodCounts.clone()
		val newPlaceBellCounts = placeBellCounts.clone()
		var newAtwScore = atwScore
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
		i = 0
		while (i<newWork.placeBells.length)
		{
			val placeBell = newWork.placeBells(i)
			if (newPlaceBellCounts(placeBell)==0)
				newAtwScore+= 1
			newPlaceBellCounts(placeBell)+= 1
			i+= 1
		}
		i = 0
		while (i<oldWork.placeBells.length)
		{
			val placeBell = oldWork.placeBells(i)
			newPlaceBellCounts(placeBell)-= 1
			if (newPlaceBellCounts(placeBell)==0)
				newAtwScore-= 1
			i+= 1
		}
		new WorkCount(index, newMethodCounts, newPlaceBellCounts, newAtwScore)
	}
}
