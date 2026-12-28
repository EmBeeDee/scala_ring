package net.snowtiger.special.stedmancinques

import net.snowtiger.ringing.{Perm, Row}
import net.snowtiger.special.stedmancinques.StedmanCourse._


object StedmanCourse
{
	val dodgePerm = Perm("132547698E0")
	val inSixPerm = Perm("3124567890E")

	val slowSixPerms = Map("P"->Perm("241638507E9"), "B"->Perm("2416385970E"), "S"->Perm("241638597E0"))
	val quickSixPerms = Map("P"->Perm("124638507E9"), "B"->Perm("1246385970E"), "S"->Perm("124638597E0"))
	val perms = Array(quickSixPerms, slowSixPerms)

	val back4 = List("1234", "2345", "3456", "4321", "5432", "6543", "4567", "7654")
	val back5 = List("12345", "23456", "54321", "65432", "34567", "76543")
	val front5Perms = List("12345", "23145", "31245", "21354", "13254", "32154").map(Perm)
	val front5 = back5.map(Row(_)).flatMap((r)=> front5Perms.map(r.apply(_))).map(_.toString)

	def apply(ch: String, calling: String) = new StedmanCourse(Row(ch), calling)

	def main(args: Array[String]): Unit = {
		val course = StedmanCourse("1243658709E", "3 4 s12 17")
		println(course.courseEnd+" "+course.music)
	}
}

trait StedmanUnit
{
	def courseHead: Row
	def courseEnd: Row
	def calling: String
	def music: List[String]
	def truthRows: Set[Row]
	def score56: Int
	def scoreBackLB5: Int
	def queens: Int
	def musicScore: Int
	def sortPreference: Int
	def isPartEnd(startCH: Row): Boolean
	def nCalls = 1+calling.count(_==' ')
}

trait StedmanBlock[T <: StedmanBlock[T]] extends StedmanUnit
{
	def withNewCourseHead(newCH: Row): T

	def trueWith(other: Set[Row]) = truthRows.forall(!other.contains(_))
}

case class StedmanCourse(courseHead: Row, calling: String) extends StedmanBlock[StedmanCourse]
{
	private val queensStr = "680T"
	val (courseEnd, music, truthRows) = parseCalling
	private val (frontMusic, backMusic) = music.partition{_.startsWith("f")}
	private val queensMusic = backMusic.filter(_==queensStr)
	/** This counts 65 course ends if sixthHomePos==5 */
	val score56 = if (courseHead.bellAt(if (LBStedman.sixthHomePos==5) 6 else 5)==5) 1 else 0
	private val backMusicCounts = (backMusic.size+score56)*3 - (queensMusic.size*2)
	val scoreBackLB5 = backMusic.count{_.length>4}
	val queens: Int = queensMusic.size
	val musicScore = backMusicCounts + frontMusic.size + scoreBackLB5*3
	val sortPreference = -100*musicScore + calling.length
	val musicStr = music.mkString(", ")+(if (score56>0) ", 56" else "")

	override def withNewCourseHead(newCH: Row) = StedmanCourse(newCH, calling)

	override def isPartEnd(startCH: Row): Boolean = true

	override def toString = courseHead+" -> "+courseEnd.extract(1,6)+" ("+musicScore+") "+calling+" ("+musicStr+")"

	/** Gives course end, list of music, strings for truth-checking */
	private def parseCalling: (Row,List[String],Set[Row]) =
	{
		var calls = calling.split(' ').toList
		var music = List[String]()
		var sixEnds = Set[Row]()

		def getCall(callPos: Int): String = {
			if (calls.isEmpty)
				"P"
			else {
				if (calls.head == "" + callPos)	{
					calls = calls.tail
					"B"
				}
				else if (calls.head == "s" + callPos)	{
					calls = calls.tail
					"S"
				}
				else "P"
			}
		}

		val longCourseHead = Row(courseHead.toString)
		var row = longCourseHead
		for (pos <- 1 to 22) {
			def applyCall(call: String) = {
				sixEnds += row
				val inSix = row.apply(inSixPerm)
				sixEnds += inSix
				sixEnds += inSix.apply(inSixPerm)
				music ++= extractMusic(row)
				row = row.apply(perms(pos % 2)(call))
				//println(row+" "+call)
			}
			applyCall(getCall(pos))
		}
		(row, music, sixEnds)
	}

	private def extractMusic(row: Row): List[String] =
	{
		val rowStr = row.toString
		val revRowStr = rowStr.reverse
		val revHandStr = row.apply(dodgePerm).toString.reverse
		var results = front5.filter(rowStr.startsWith).map("f"+_)
		back5.find(revRowStr.startsWith).orElse(back5.find(revHandStr.startsWith)).
				orElse(back4.find(revRowStr.startsWith)).orElse(back4.find(revHandStr.startsWith)).
				map(_.reverse).orElse(queensPresent(revRowStr)).orElse(queensPresent(revHandStr)).
				foreach{m=> results = m::results}
		results
	}

	private def queensPresent(revRowStr: String): Option[String] = //None
		Option.when(revRowStr.startsWith("086"))(queensStr)

}

case class StedmanMultiCourse(courseHead: Row, calling: String, partEndPerm: Perm) extends StedmanBlock[StedmanMultiCourse]
{
	val courses = genCourses
	val firstPartCourse = courses.head
	override val courseEnd: Row = firstPartCourse.courseEnd
	override val music: List[String] = courses.flatMap(_.music)
	override val truthRows: Set[Row] = courses.map(_.truthRows).toSet.flatten
	override val score56: Int = courses.map(_.score56).sum
	override val scoreBackLB5: Int = courses.map(_.scoreBackLB5).sum
	override val queens: Int = courses.map(_.queens).sum
	override val musicScore: Int = courses.map(_.musicScore).sum
	override val sortPreference: Int = courses.map(_.sortPreference).sum
	override def withNewCourseHead(newCH: Row): StedmanMultiCourse = StedmanMultiCourse(newCH, calling, partEndPerm)

	override def isPartEnd(startCH: Row): Boolean = courses.tail.exists(_.courseEnd==startCH)

	override def toString = courseHead+" -> "+courseEnd.extract(1,6)+" ("+musicScore+") "+calling+" "+
			courses.map(_.musicStr).mkString("(", ") (", ")")

	private def genCourses: List[StedmanCourse] =
	{
		var courses = List(StedmanCourse(courseHead, calling))
		var ch = courseHead.permuteBy(partEndPerm)
		while (ch!=courseHead)
		{
			courses = StedmanCourse(ch, calling)::courses
			ch = ch.permuteBy(partEndPerm)
		}
		courses.reverse
	}

}