package net.snowtiger.spliced.atw

import net.snowtiger.spliced.atw.NewAtwGroupFinder.{CourseSet, allCOs}
import net.snowtiger.spliced.atw.NewAtwSetCombiner.makeCSTree
import net.snowtiger.spliced.search.coursingorder.CoursingOrder

/**
 * @author mark
 */

object NewAtwSetLinker
{
	val allCourseSets = NewAtwGroupFinder.findCourseSets()
	var courseSets = allCourseSets

	var chsToSearch = List[CoursingOrder]()

	val primaryCSTree = makeCSTree(courseSets)
	var courseSetTreesPerCO = allCOs.map(co=> (co, primaryCSTree.permuteBy(co))).toMap

	val lc = "MWHHH WHHH WHHH MWHHH WHHH WHHH MWHHH WHHH WHHH"

	def main(args: Array[String]): Unit = {
		findCombsForComp(LinkedComposition(lc))
	}

	def findCombsForComp(lc: LinkedComposition): Unit = {
		courseSetTreesPerCO = courseSetTreesPerCO.flatMap(p=> p._2.prune(lc.allCos).map(cst=> (p._1,cst)))
		chsToSearch = (lc.entryExits.filter(_._1==0).map(_._2).toSet-CoursingOrder.Start).toList
		findCombinations()
	}

	def findCombinations(): Unit = {
		println("Searching...")
		val csBySize = courseSets.groupBy(_.uniqueCos.size)
		for (cs <- csBySize)
			combine(cs._2.head)
	}

	def combine(startingWith: CourseSet): Unit = {
		val csc = NewCourseSetComp(Nil, startingWith.cos.map(co=> Set()), Set()).tryAdd(startingWith).get
		combine(csc, chsToSearch)
	}

	def combine(csc: NewCourseSetComp, left: List[CoursingOrder]): Unit =
		left match {
			case Nil => out(csc)
			case head::tail => {
				val csToTry = courseSetTreesPerCO(head).getAllTrue(csc)
				if (csToTry.isEmpty)
					out(csc)
				else
					for (cs <- csToTry)
						combine(csc.doAdd(cs), tail)
				combine(csc, tail)
			}
		}

	def out(csc: NewCourseSetComp): Unit = {
		if (csc.uniqueCOs.size>14 && csc.smallestCoIncidence>3)
			csc.printIfHasCompositions()
	}
}