package net.snowtiger.special.stedmancinques

import net.snowtiger.ringing.Row
import net.snowtiger.special.stedmancinques.LBStedman.allCallings

import scala.collection.mutable

/**
 * @author mark
 */

class IrregularTwoPartFinder(
	minCourses: Int,
	maxCoursesInPart: Int,
	minMusicPerCourse: Int,
	minAvMusic: Double,
	partEndPerm: String)
		extends CompFinder[StedmanMultiCourse](
			minCourses, maxCoursesInPart, minMusicPerCourse, minAvMusic, LBStedman.genMultiCourse(partEndPerm))
{
	val singleCourseCache = mutable.Map[(Row,String),StedmanCourse]()

	def findComps(chToTry: String): Unit =
	{
		def findSingleCourseCallings(courseHead: Row, truthSet: Set[Row]): List[StedmanCourse] =
		{
			def findBestCalling(callings: List[String]): Option[StedmanCourse] =
			{
				val courses = callings.map{c=> singleCourseCache.getOrElseUpdate(Tuple2(courseHead, c), StedmanCourse(courseHead, c))}
				val trueCourses = courses.filter{_.trueWith(truthSet)}
				if (trueCourses.isEmpty)
					None
				else
					Some(trueCourses.minBy{_.sortPreference})
			}

			allCallings.values.flatMap(findBestCalling).toList.sortBy{_.sortPreference}
		}

		val start = Row(chToTry)
		for (sc <- findSingleCourseCallings(start, Set()))
		{
			def finishIrregularTwoPart(revCourses: List[StedmanMultiCourse], truthSet: Set[Row], start: Row): Boolean =
			{
				val partEnd = revCourses.head.courseEnd
				val courses = revCourses.reverse
				val linkTo = courses.head.courses.tail.head.courseHead
				val augmentedRevCourses: List[StedmanUnit] = (sc::courses).reverse
				findSingleCourseCallings(partEnd, truthSet).filter(_.courseEnd==linkTo).foreach(linkCourse=>{
					basicOutput(linkCourse::augmentedRevCourses, truthSet, start)
				})
				false
			}


			findComp(sc.courseEnd, sc.truthRows, Nil, finishIrregularTwoPart)
		}
	}
}