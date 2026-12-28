package net.snowtiger.special.grandsirecaters

import net.snowtiger.ringing.{Music, NamedMethod, Row}
import net.snowtiger.spliced.score.{Music3Course, MusicQueens, MusicRun}

import scala.collection.mutable

/**
 * @author mark
 */

object Grandsire
{
	val grandsire = NamedMethod("Grandsire", 9, "3.1.9.1.9.1.9.1.9.1.9.1.9.1.9.1.9.1")
	val grandsireBobbed = NamedMethod("Bobbed Grandsire", 9, "3.1.9.1.9.1.9.1.9.1.9.1.9.1.9.1.3.1")
	val grandsireSingled = NamedMethod("Singled Grandsire", 9, "3.1.9.1.9.1.9.1.9.1.9.1.9.1.9.1.3.123")

	def maskBackBellPos(row: Row) = row.maskFrontBells(6).maskBackBells(3, 'B')
	val maskedCourseEnd = maskBackBellPos(Row(9))
	val maskedFirstLeadEnd = maskBackBellPos(grandsire.firstLeadHead)
	def missesCourseEnd(maskedLH: Row, call: Call) = call!=PLAIN && maskedLH==maskedFirstLeadEnd
	val allowedBackBellPositions = (grandsire.leadHeads++grandsireBobbed.leadHeads).toSet.map(maskBackBellPos)
	def tenorsNotCoursingLeadend(lh: Row, call: Call) = {
		val maskedLH = maskBackBellPos(lh)
		val coursing = List(2,3,5,7,8,6,4).map(maskedLH.bells).mkString
		// The string checks are a simple way to ensure coursing pairs, no matter what the course structure (hunt or no)
		coursing.contains("*B*") || coursing.contains("*BB*") || missesCourseEnd(maskedLH, call)
	}

	case class Call(symbol: String, method: NamedMethod) {
		def leadFrom(lh: Row): (List[Row], Row) = method.generateLeadAndNextLH(lh)
	}
	val PLAIN = Call("", grandsire)
	val BOB = Call("-", grandsireBobbed)
	val SINGLE = Call("S", grandsireSingled)
	val CALLS = List(PLAIN, BOB, SINGLE)

	case class MusicCounts(counts: mutable.LinkedHashMap[String,(Music,Int)]) {
		def this(rows: List[Row], music: Music*) = this(mutable.LinkedHashMap.newBuilder.addAll(music.map(m=> (m.name,(m,m.countMusic(rows))))).result())
		def add(other: MusicCounts): MusicCounts = {
			MusicCounts(counts.map(mc => (mc._1, (mc._2._1, mc._2._2+other.counts.getOrElse(mc._1, (null,0))._2))))
		}
		override def toString: String = counts.map(mc=> mc._1+"="+mc._2._2).mkString(" ")
		def shortString = counts.map(mc=> mc._2._2).mkString("/")
	}

	/** Counts course ends with 56 */
	class Music56 extends Music {
		override def name: String = "56"
		override def countMusic(row: Row): Int =
			if (row.bellAt(1)==1 &&
					((row.bellAt(5)==5 && row.bellAt(6)==6) || (row.bellAt(5)==6 && row.bellAt(6)==5)) &&
					row.bellAt(7)>=7 && row.bellAt(8)>=7 && row.bellAt(9)>=7)
					1 else 0
	}

	def makeMusic(rows: List[Row]): MusicCounts =
		new MusicCounts(rows, new Music3Course, new MusicRun(4), new MusicRun(5), new Music56)

	case class Lead(lh: Row, le: Row, call: Call, rows: Set[Row], music: MusicCounts) {
		def hasAllowedBackBells: Boolean = !tenorsNotCoursingLeadend(le, call)
		override def toString: String = le.extract(2,9)+" "+call.symbol
	}

	val musicCourse = new Music3Course
	val musicRuns = new MusicRun(4)
	val musicQueens = new MusicQueens

	private def makeLead(lh: Row, call: Call): Lead = {
		val (rows,nextLH) = call.leadFrom(lh)
		val music = makeMusic(rows)
		Lead(lh, nextLH, call, Set(rows.head, rows.tail.head, rows.last, rows(rows.size-2)), music)
	}

	val leads = mutable.Map[(Row,Call),Lead]()

	def getLead(lh: Row, call: Call): Lead = leads.getOrElseUpdate((lh,call), makeLead(lh, call))

	case class Block(start: Row, end: Row, allRows: Set[Row], revLeads: List[Grandsire.Lead], extraRows: Int) {
		def this(start: Row) = this(start, start, Set(), List(), 0)
		def this(start: Row, extras: Set[Row]) = this(start, start, extras.toSet, List(), extras.size)
		def reached(lh: Row) = lh.matches(end)
		def size = revLeads.size
		def isTrue: Boolean = revLeads.isEmpty || (!allRows(end)  && allRows.size==extraRows+revLeads.head.rows.size*revLeads.size)
		def isAllowedForCoursingTenors: Boolean = revLeads.isEmpty || revLeads.head.hasAllowedBackBells
		def canBeExtendedWithCoursingTenors: Boolean = revLeads.size==0 || (isAllowedForCoursingTenors && isTrue)
		def add(call: Call) = {
			val newLead = getLead(end, call)
			Block(start, newLead.le, allRows++newLead.rows, newLead::revLeads, extraRows)
		}
		lazy val music: MusicCounts = revLeads.map(_.music).reduce((m1,m2) => m1.add(m2))
		def printLeads() = {
			println(start.extract(2,9))
			revLeads.reverse.foreach(println(_))
			println(String.format("leads %d %s", revLeads.size, music.toString))
			println()
		}
		def printCourses() = {
			println(start.extract(2,9))
			val leads = revLeads.reverse
			val it = leads.iterator
			var leadNum = 0
			var revCalling: List[String] = Nil
			var courseMusic: Option[MusicCounts] = None
			while (it.hasNext) {
				val lead = it.next()
				leadNum+= 1
				courseMusic = courseMusic.map(_.add(lead.music)).orElse(Some(lead.music))
				if (lead.call!=PLAIN) {
					revCalling = (""+(if (lead.call==SINGLE) "s" else "")+leadNum)::revCalling
				}
				if (maskBackBellPos(lead.le)==maskedCourseEnd || !it.hasNext) {
					val calling = revCalling.reverse.mkString(".")
					println(lead.le.extract(2,9)+" "+calling+" "+(" "*(14-calling.length))+courseMusic.get.shortString)
					leadNum = 0
					revCalling = Nil
					courseMusic = None
				}
			}
			println(String.format("leads %d %s", revLeads.size, music.toString))
			println("List("+leads.map(l=> "\""+l.lh+"\",\""+l.le+"\"").mkString(", ")+")")
			println()
		}
	}

}