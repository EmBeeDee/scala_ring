package net.snowtiger.special.stedmancinques

import net.snowtiger.ringing.{Perm, Row}

import scala.collection.mutable

/**
 * @author mark
 */

object LBStedman
{
	//* Map of course end from rounds -> calling which produces that */
	val allCallings = mutable.Map[Row,List[String]]()

	val maxCallsPerCourse = 5

	val basicPositions = mutable.LinkedHashMap(5 ->"PBS", 6->"PBS", 7->"PBS", 9->"PS", 14->"PS", 16->"PS", 18->"PBS", 19->"PBS")
	val positionsTittums_s4_6_16 = mutable.LinkedHashMap(4-> "S", 6->"B", 9->"PS", 16->"B", 18->"PBS", 19->"PBS")
	val positionsTittums_4_6_s14_16 = mutable.LinkedHashMap(4-> "B", 6->"B", 9->"PS", 14->"S", 16->"B", 18->"PBS", 19->"PBS")
	val positionsHandstroke_3_4_s12_17 = mutable.LinkedHashMap(3->"B", 4->"B", 7->"PBS", 9->"PS", 12->"S", 16->"PBS", 17->"BS", 18->"PBS", 19->"PBS")

	val hhCallings = List(basicPositions, positionsHandstroke_3_4_s12_17)
	//val tittumsCallings = List(basicPositions, positionsTittums_s4_6_16, positionsTittums_4_6_s14_16)
	val tittumsCallings = List(positionsTittums_s4_6_16, positionsTittums_4_6_s14_16)

	//val backBells = "5678E90"
	//val backBells = "6587E90"
	//val backBells = "658709E"
	val backBells = "657809E"
	val sixthHomePos = 5+backBells.indexOf("6")

	def main(args: Array[String]): Unit =
	{
		val allowedCallings = if (backBells=="658709E") hhCallings else if (backBells=="6587E90") tittumsCallings else
			List(basicPositions)
		findAllCallings(allowedCallings)
		//allCallings = allCallings.sortBy(_.size).filter{_.size<15}
		//findCompFrom(Row("2341658709E"))

		val chsToTry = Row.generateAll(4)

		//findComps(chsToTry1, (ch,calling)=>StedmanCourse(ch, calling))
		//findComps(chsToTry4.map(_+backBells), (ch,calling)=>StedmanMultiCourse(ch, calling, Perm("5432167890E")))
		//findComps(chsToTry4.map(_+backBells), (ch,calling)=>StedmanMultiCourse(ch, calling, Perm("2143567890E")))

		//val finder = new CompFinder(7, 7, 6, 9, genMultiCourse("2143567890E"))
		//val finder = new CompFinder(7, 7, 6, 9, genMultiCourse("3412567890E"))
		//val finder = new CompFinder(7, 7, 6, 9, genMultiCourse("4321567890E"))
		//val finder = new CompFinder(7, 7, 6, 9, genMultiCourse("1325467890E"))
		//val finder = new CompFinder(7, 7, 6, 9, genMultiCourse("1452367890E"))
		//val finder = new CompFinder(7, 7, 6, 9, genMultiCourse("1543267890E"))
		//val finder = new CompFinder(7, 7, 6, 9, genMultiCourse("5432167890E"))
		//finder.findComps(List("2314"+backBells), finder.output)
		//finder.findComps(chsToTry2.map(_+backBells), finder.output)
		//finder.findComps(chsToTry3.map(_+backBells), finder.output)
		//finder.findComps(chsToTry4.map(_+backBells), finder.output)

		//val finder = new IrregularTwoPartFinder(4,4, 4, 7.0, "1325467890E")
		//val finder = new IrregularTwoPartFinder(4,4, 4, 7.0, "2143567890E")
		//val finder = new IrregularTwoPartFinder(4,4, 4, 7.0, "4321567890E")
		//val finder = new IrregularTwoPartFinder(4,4, 4, 7.0, "5432167890E")
		//val finder = new IrregularTwoPartFinder(4,4, 4, 7.0, "1452367890E")
		//val finder = new IrregularTwoPartFinder(4,4, 4, 7.0, "3412567890E")
		//finder.findComps("2314"+backBells)

		//val finder = new IrregularTwoPartFinder(6, 6, 6, 8, "2143567890E")
		//val finder = new IrregularTwoPartFinder(6, 6, 6, 8, "3412567890E")
		//val finder = new IrregularTwoPartFinder(6, 6, 6, 8, "4321567890E")
		//val finder = new IrregularTwoPartFinder(6, 6, 6, 8, "1325467890E")
		//val finder = new IrregularTwoPartFinder(6, 6, 6, 8, "1543267890E")
		//val finder = new IrregularTwoPartFinder(6, 6, 6, 8, "5432167890E")
		//val finder = new IrregularTwoPartFinder(6, 6, 6, 8, "1452367890E")
		//finder.findComps("1342"+backBells)

		/*
		val finder = new CompFinder(3, 3, 3, 5, genCourse)
		for (r <- Row.generateAll(5)) {
			val ch = r.extract(1,4).toString+"6"+r.bellAt(5)+"87E90";
			finder.findComps(List(ch), singleBlockOutputMustHaveQueens(finder,2))
		}
		*/

		//*
		//val finder = new CompFinder(4, 4, 4, 6.5, genCourse)
		val finder = new CompFinder(5, 5, 3, 6, genCourse)
		for (r <- Row.generateAll(5)) {
			if (r.bellAt(5)!=5) {
				val ch = r.extract(1,4).toString+"6"+r.bellAt(5)+"8709E";
				finder.findComps(List(ch), singleBlockOutputMustEndInRounds(finder,0))
			}
		}
		//*/

		println
		for (b <- finder.best)
			println(b._1+" courses: "+b._2)
	}

	def singleBlockOutputMustEndInRounds(finder: CompFinder[StedmanCourse], nQueens: Int)(revCourses: List[StedmanCourse], truthSet: Set[Row], start: Row): Boolean =
	{
		if (revCourses.head.courseEnd==Row("1342658709E"))
			singleBlockOutputMustHaveQueens(finder, nQueens)(revCourses, truthSet, start)
		else
			true
	}


	def singleBlockOutputMustHaveQueens(finder: CompFinder[StedmanCourse], nQueens: Int)(revCourses: List[StedmanCourse], truthSet: Set[Row], start: Row): Boolean =
	{
		if (revCourses.filter(_.musicStr.contains("680T")).size>=nQueens)
			finder.basicOutput(revCourses, truthSet, start)
		else
			true
	}


	def genCourse(ch: Row, calling: String) = StedmanCourse(ch, calling)
	def genMultiCourse(perm: String)(ch: Row, calling: String) = StedmanMultiCourse(ch, calling, Perm(perm))

	def findAllCallings(allowedCallingsList: List[mutable.LinkedHashMap[Int,String]]) =
	{
		println("Callings: ")
		for (callings <- allowedCallingsList) {
			println("Analysing callings for "+callings)
			val positions: Map[Int,String] = callings.toMap
			val forcedCalls = positions.values.count(!_.contains("P"))

			def recurse(remaining: List[Int], revCalling: List[String]): Unit = remaining match
			{
				case head::tail => {
					val allowedCalls = positions(head)
					if (allowedCalls.contains("P"))
						recurse(tail, revCalling)
					if (allowedCalls.contains("B"))
						recurse(tail, (""+head)::revCalling)
					if (allowedCalls.contains("S"))
						recurse(tail, ("s"+head)::revCalling)
				}
				case Nil => {
					val calling = revCalling.reverse.mkString(" ")
					val course = StedmanCourse("1234567890E", calling)
					val courseEnd = course.courseEnd
					if (courseEnd.bellAt(sixthHomePos)==sixthHomePos && !courseEnd.isRounds &&
							revCalling.size-forcedCalls<=maxCallsPerCourse)
					{
						allCallings+= courseEnd->(calling::allCallings.getOrElse(courseEnd, Nil))
						//println(courseEnd+" "+calling)
					}
				}
			}
			
			recurse(callings.keys.toList, Nil)
		}
		println("Total = "+allCallings.values.map{_.size}.sum+" unique courseheads = "+allCallings.size)
	}
}