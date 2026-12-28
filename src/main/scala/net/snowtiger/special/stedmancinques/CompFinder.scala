package net.snowtiger.special.stedmancinques

import net.snowtiger.ringing.Row
import net.snowtiger.special.stedmancinques.LBStedman.allCallings

import scala.collection.mutable

/**
 * @author mark
 */

class CompFinder[T <: StedmanBlock[T]](
		val minCourses: Int,
		val maxCourses: Int,
		val minMusicPerCourse: Int,
		val minAvMusic: Double,
		gen: (Row, String)=>T)
{
	val best = mutable.Map[Int,Int]()

	protected val courseCache = mutable.Map[(Row,String),T]()

	def findComps(chsToTry: List[String], output: (List[T], Set[Row], Row)=>Boolean): Unit =
	{
		for (ch <- chsToTry)
			findComp(Row(ch), Set(Row("132547698E0")), Nil, output)
	}

	protected def findComp(start: Row, truthSet: Set[Row], revCourses: List[T],
												 output: (List[T], Set[Row], Row)=>Boolean): Unit =
	{
		def recurse(ch: Row, truthSet: Set[Row], revCourses: List[T]): Unit =
		{
			if (revCourses.size<maxCourses)
			{
				val musicalCourses = findMusicalCallings(ch, truthSet)
				for (course <- musicalCourses)
				{
					val newTruth = truthSet++course.truthRows
					val newRevCourses = course::revCourses
					if (newRevCourses.size<minCourses || output(newRevCourses, newTruth, start))
						recurse(course.courseEnd, newTruth, newRevCourses)
				}
			}
		}
		recurse(start, truthSet, revCourses)
	}

	protected def ifMusical(ch: Row, calling: String): Option[T] =
	{
		val course = courseCache.getOrElseUpdate(Tuple2(ch, calling), gen(ch, calling))
		Option.when(course.musicScore>=minMusicPerCourse)(course)
	}

	protected def findMusicalCallings(courseHead: Row, truthSet: Set[Row]): List[T] =
	{
		/** Finds the best calling for a given coursehead->end permutation - the one with best score and shortest calling */
		def findBestCalling(callings: List[String]): Option[T] =
		{
			val musicalCourses = callings.flatMap{ifMusical(courseHead, _)}
			val trueCourses = musicalCourses.filter{_.trueWith(truthSet)}
			if (trueCourses.isEmpty)
				None
			else
				Some(trueCourses.minBy{_.sortPreference})
		}

		allCallings.values.flatMap(findBestCalling).toList.sortBy{_.sortPreference}
	}

	def basicOutput(revCourses: List[StedmanUnit], truthSet: Set[Row], start: Row): Boolean =
	{
		val totalMusic = revCourses.map{_.musicScore}.sum
		val length = revCourses.size
		val musicPerCourse = totalMusic.toFloat/length
		val prevBest = best.getOrElse(length, 0)
		if (totalMusic>prevBest)
			best+= length->totalMusic
		val total56 = revCourses.map{_.score56}.sum
		val totalBackLB5 = revCourses.map{_.scoreBackLB5}.sum
		val totalQueens = revCourses.map{_.queens}.sum

		val nCalls = revCourses.map(_.nCalls).sum
		val maxCalls = revCourses.map(_.nCalls).max
		if (musicPerCourse>=minAvMusic)
		{
			println
			println(revCourses.size + " courses, " + nCalls+"/"+maxCalls+ " calls, music = " + totalMusic+"/"+totalBackLB5+"/"+total56+"/"+totalQueens + " " + musicPerCourse)
			for (course <- revCourses.reverse)
				println(course)
		}
		false
	}

	def singleBlockOutput(revCourses: List[T], truthSet: Set[Row], start: Row): Boolean =
	{
		basicOutput(revCourses, truthSet, start)
	}

	def singleBlockOutputWithTarget(targetCH: Row)(revCourses: List[T], truthSet: Set[Row], start: Row): Boolean =
	{
		val lastCourse = revCourses.head
		if (lastCourse.courseEnd==targetCH)
			basicOutput(revCourses, truthSet, start)
		else
			true
	}

	def output(revCourses: List[T], truthSet: Set[Row], start: Row): Boolean =
	{
		val lastCourse = revCourses.head
		if (lastCourse.isPartEnd(start))
			basicOutput(revCourses, truthSet, start)
		else
			true
	}

	def multiPartOutput(revCourses: List[T], truthSet: Set[Row], start: Row): Boolean =
	{
		val touch = revCourses.reverse

		def addPart(remainingPart: List[T], revCourses: List[T], truthSet: Set[Row]): Unit = {
			val ch = revCourses.head.courseEnd
			remainingPart match {
				case Nil => {
					if (revCourses.head.courseEnd==start && revCourses.size>=minCourses)
						basicOutput(revCourses, truthSet, start)
					else
						addPart(touch, revCourses, truthSet)
				}
				case course::rest => {
					val nextCourse = course.withNewCourseHead(ch)
					val nextTruthSet = truthSet ++ nextCourse.truthRows
					if (nextTruthSet.size == truthSet.size+nextCourse.truthRows.size) {
						addPart(rest, nextCourse::revCourses, nextTruthSet)
					}
				}
			}
		}

		val lastCourse = revCourses.head
		if (lastCourse.courseEnd!=start)
			addPart(touch, revCourses, truthSet)
		false
	}


}