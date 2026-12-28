package net.snowtiger.spliced.atw

import net.snowtiger.spliced.atw.NewAtwGroupFinder.CourseSet
import net.snowtiger.spliced.search.coursingorder.CoursingOrder

import scala.util.Random

/**
 * @author mark
 */

object NewAtwSetCombiner
{
	val allCos =  NewAtwGroupFinder.allCOs
	var courseSetsPerCO = Map[CoursingOrder,List[CourseSet]]()

	val allCourseSets = NewAtwGroupFinder.findCourseSets() //.filter(_.uniqueCos.size==7) //.filter(_.order<60) //.filter(_.uniqueCos.size>=6)
	var courseSets = allCourseSets

	var chsToSearch = allCos.filter(co=> co!=CoursingOrder.Start)

	println("Making course set trees...")
	def makeCSTree(xs: List[CourseSet]): CourseSetTree = {
		var courseSetTree = new CourseSetTree(xs.head.cos)
		xs.tail.foreach(cs=> courseSetTree = courseSetTree.add(cs))
		courseSetTree
	}
	var primaryCSTree: CourseSetTree = _
	var courseSetTreesPerCO: Map[CoursingOrder,CourseSetTree] = _

	val MaxSize = 9
	val MaxCos = 12
	val MinCoFrequency = 1

	def main(args: Array[String]): Unit =
	{
		println()
		println("Combining... ")

		//courseSets = allCourseSets.filter(_.uniqueCos.size==7) //.filter(_.order<60)
		courseSets = allCourseSets.filter(_.fixed=="6")
		chsToSearch = chsToSearch.filter(_.raw.endsWith("6"))
		primaryCSTree = makeCSTree(courseSets)
		courseSetTreesPerCO = chsToSearch.map(co=> (co, primaryCSTree.permuteBy(co))).toMap

		findCombsAndLink()
		println("Done")
	}

	def findCombsAndLink(): Unit = {
		def link(courseSetComp: NewCourseSetComp): Unit =
			courseSetComp.printIfHasCompositions()
		findCombinations(link)
	}

	def findCombsAndPrint(): Unit = {
		courseSets.foreach(println)
		println()
		println("Searching... ")
		findCombinations(_.output(System.out))
	}

	def findCombinations(out: NewCourseSetComp=>Unit): Unit = {
		val csBySize = courseSets.groupBy(_.uniqueCos.size)
		for (cs <- csBySize)
			combine(cs._2.head, out)
	}

	def combine(startingWith: CourseSet, out: NewCourseSetComp=>Unit): Unit = {
		val csc = NewCourseSetComp(Nil, startingWith.cos.map(co=> Set()), Set()).tryAdd(startingWith).get
		combine(csc, chsToSearch, out)
	}

	def combine(csc: NewCourseSetComp, left: List[CoursingOrder], out: NewCourseSetComp=>Unit): Unit = {
		if (csc.methods.size<=MaxSize && csc.uniqueCOs.size<=MaxCos && csc.smallestCoIncidence>=MinCoFrequency)
				out(csc)
		if (left.nonEmpty && csc.methods.size<MaxSize && csc.uniqueCOs.size<=MaxCos) {
			val co = left.head

			if (true)
			{
				val csToTry = courseSetTreesPerCO(co).getAllTrue(csc)
				for (cs <- csToTry)
					combine(csc.doAdd(cs), left.tail, out)
			}
			else
			{
				val csToTry = courseSetsPerCO.getOrElse(co, permuteCourseSetsBy(co))
				courseSetsPerCO += co -> csToTry
				for (cs <- csToTry)
					csc.tryAdd(cs) match
					{
						case Some(newCsc) => combine(newCsc, left.tail, out)
						case None =>
					}
			}
			combine(csc, left.tail, out)
		}
	}

	def permuteCourseSetsBy(co: CoursingOrder) =
		courseSets.map(_.permuteBellsBy(co))


	case class CourseSetTree(co: CoursingOrder, next: Map[CoursingOrder,CourseSetTree]) {
		def this(co: List[CoursingOrder]) = this(co.head, if (co.tail.isEmpty) Map() else Map(co.tail.head->new CourseSetTree(co.tail)))

		def doPermBy(permedCO: CoursingOrder, perm: CoursingOrder): CourseSetTree =
			CourseSetTree(permedCO, next.map(p=> {val x = p._1.permBellsBy(perm); x->p._2.doPermBy(x, perm)}))

		def permuteBy(perm: CoursingOrder): CourseSetTree =
			doPermBy(co.permBellsBy(perm), perm)

		private def doAdd(cos: List[CoursingOrder]): CourseSetTree = cos match {
			case Nil => this
			case head::tail => next.get(head) match {
				case None => CourseSetTree(co, next+(head->new CourseSetTree(cos)))
				case Some(cst) => CourseSetTree(co, next+(head->cst.doAdd(tail)))
			}
		}
		def add(cs: CourseSet): CourseSetTree = {
			if (cs.cos.head != co) throw new Exception("Course set " + cs + " doesn't match tree starting " + co)
			else doAdd(cs.cos.tail)
		}

		def prune(allowed: Set[CoursingOrder]): Option[CourseSetTree] =
		{
			if (allowed(co)) {
				if (next.isEmpty) Some(this)
				else {
					val prunedNext = next.flatMap(p=> p._2.prune(allowed).map(pruned=> (p._1,pruned)))
					if (prunedNext.isEmpty) None
					else Some(CourseSetTree(co,prunedNext))
				}
			}
			else None
		}

		private def doPickRandomTrue(cosPerTenorPos: List[Set[CoursingOrder]]): List[CoursingOrder] = cosPerTenorPos match {
			case Nil => Nil
			case used::remaining => {
				val available = next.values.filter(cst=> !used(cst.co))
				if (available.isEmpty) Nil
				else {
					val chosen = available.toList(Random.nextInt(available.size))
					chosen.co :: chosen.doPickRandomTrue(remaining)
				}
			}
		}

		def pickRandomTrue(comp: NewCourseSetComp): Option[CourseSet] = {
			val cos = co::doPickRandomTrue(comp.cosPerTenorPos.tail)
			if (cos.size==comp.cosPerTenorPos.size) Some(CourseSet(cos))
			else None
		}

		private def doGetAllTrue(cosPerTenorPos: List[Set[CoursingOrder]]): List[List[CoursingOrder]] =
		{
			if (cosPerTenorPos.head(co)) Nil
			else if (cosPerTenorPos.tail.isEmpty) List(List(co))
			else next.values.toList.flatMap(_.doGetAllTrue(cosPerTenorPos.tail)).map(co::_)
		}

		def getAllTrue(comp: NewCourseSetComp): List[CourseSet] =
			doGetAllTrue(comp.cosPerTenorPos).map(CourseSet)
	}

}