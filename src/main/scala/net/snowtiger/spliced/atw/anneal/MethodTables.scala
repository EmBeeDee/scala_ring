package net.snowtiger.spliced.atw.anneal

import net.snowtiger.ringing.{PN, Row}
import net.snowtiger.spliced.atw.AtwMethodBuilder
import net.snowtiger.spliced.atw.construct._

import scala.collection.mutable
import scala.collection.mutable.ArrayBuffer
import scala.util.Random

/** All the rows of major, numbered so that a change can be looked up instead of worked out. */
object MajorRows
{
	val rows: Array[Row] = Row.generateAll(8).toArray
	val size = rows.length
	private val numbers = rows.zipWithIndex.toMap
	private val changes = mutable.Map[PN,Array[Int]]()

	def numberOf(row: Row) = numbers(row)

	/** The number of the row which follows each row when the given change is rung. */
	def after(pn: PN): Array[Int] = changes.getOrElseUpdate(pn, rows.map(r=> numberOf(r.apply(pn))))
}

/** How much each kind of music counts for. The method music is that of each method's own first lead; the rest is music in the composition. */
case class MusicWeights(methodMusic: Double, total: Double, r5678: Double)
{
	def value(methodMusic: Int, total: Int, r5678: Int) = this.methodMusic*methodMusic+this.total*total+this.r5678*r5678
	def value(score: AtwScore): Double = value(score.methodMusic, score.music.total, score.music.r5678)
}

/** The music of a complete choice of methods, starting from the given rotation, which is a number into the course heads of the tables. */
case class AtwScore(methodMusic: Int, music: CompMusic, rotation: Int)
{
	override def toString = methodMusic+" ("+music+")"
}

/**
 * One method which fits the plan for one letter.
 *
 * @param marks everything the method uses which no other method may share: its rows in the composition, then the blue lines of
 *              its seven leads and its work above the treble.
 * @param start a number shared by all methods starting with the same two changes.
 */
class MethodOption(val position: Int, val halfLead: List[PN], val marks: Array[Int], val start: Int, val methodMusic: Int,
									 val total: Array[Short], val r5678: Array[Short], val queens: Array[Boolean])
{
	def value(weights: MusicWeights, rotation: Int) = weights.value(methodMusic, total(rotation), r5678(rotation))

	override def toString = PN.output(halfLead)+" ("+methodMusic+")"
}

/**
 * Every method which could be used for each letter of a plan, sorted by place notation so that similar methods are close together.
 *
 * @author mark
 */
class MethodTables(val plan: AtwPlan, halfLeads: Map[Char,Iterable[List[PN]]])
{
	import MethodTables._

	private val methodLeads = plan.methodLeads
	val nMethods = methodLeads.size
	val nRotations = nMethods

	/** Marks are numbered from zero up to this: the rows first, then lines and work above the treble as they are met. */
	private var marksUsed = MajorRows.size
	def nMarks = marksUsed
	private val lineNumbers = mutable.HashMap[Long,Int]()
	private val aboveNumbers = mutable.HashMap[String,Int]()
	private val startNumbers = mutable.HashMap[List[PN],Int]()
	def nStarts = startNumbers.size

	val options: Vector[Array[MethodOption]] =
	{
		AtwMethodBuilder.buildCompMusicForRows(methodLeads)
		val rowMusic = MajorRows.rows.map(AtwMethodBuilder.compMusicForRows(_).perRotation.toArray)
		AtwMethodBuilder.clearCompMusic
		plan.letters.zipWithIndex.map{(p)=>
			halfLeads(p._1).toArray.sortBy(PN.output).map(makeOption(p._2, _, rowMusic))
		}
	}

	def size = options.map(_.length).sum

	private def newMark() =
	{
		marksUsed+= 1
		marksUsed-1
	}

	private def makeOption(position: Int, halfLead: List[PN], rowMusic: Array[Array[CompMusic]]): MethodOption =
	{
		require(halfLead.size==ChangesInHalfLead, "Not a half lead: "+PN.output(halfLead))
		val marks = new Array[Int](MarksPerMethod)
		val total = new Array[Short](nRotations)
		val r5678 = new Array[Short](nRotations)
		val queens = new Array[Boolean](nRotations)
		var n = 0
		for (start <- methodLeads(position).rows)
		{
			var row = MajorRows.numberOf(start)
			for (pn <- halfLead)
			{
				marks(ShuffledRows(n)) = row
				n+= 1
				val music = rowMusic(row)
				var r = 0
				while (r<nRotations)
				{
					total(r) = (total(r)+music(r).total).toShort
					r5678(r) = (r5678(r)+music(r).r5678).toShort
					queens(r)|= music(r).queens
					r+= 1
				}
				row = MajorRows.after(pn)(row)
			}
		}
		for (line <- blueLines(halfLead))
		{
			marks(n) = lineNumbers.getOrElseUpdate(line, newMark())
			n+= 1
		}
		val above = methodLeads(position).lhGroup+PN.output(halfLead.take(10).zip(SectionTables.TreblePath).map(p=> p._1.placesAbove(p._2)))
		marks(n) = aboveNumbers.getOrElseUpdate(above, newMark())
		new MethodOption(position, halfLead, marks, startNumbers.getOrElseUpdate(halfLead.take(2), startNumbers.size), methodMusic(halfLead),
			total, r5678, queens)
	}

	/** Scores one method for each letter, from the rotation of the composition which the weights like best. */
	def score(chosen: Seq[MethodOption], weights: MusicWeights): AtwScore =
	{
		val methodMusic = chosen.map(_.methodMusic).sum
		(0 until nRotations).map{(r)=>
			AtwScore(methodMusic, CompMusic(chosen.map(_.total(r).toInt).sum, chosen.map(_.r5678(r).toInt).sum, chosen.exists(_.queens(r))), r)
		}.maxBy(weights.value(_: AtwScore))
	}

	def composition(chosen: Seq[MethodOption]) = AtwComposition(plan, plan.letters.zip(chosen.map(_.halfLead)).toMap)

	/** Whether no two methods share a mark, and no start is used too often. */
	def isComplete(chosen: Seq[MethodOption]) =
		chosen.flatMap(_.marks).distinct.size==chosen.size*MarksPerMethod && chosen.groupBy(_.start).values.forall(_.size<=MaxSameStart)
}

object MethodTables
{
	private val ChangesInHalfLead = 16
	private val RowsPerMethod = 224
	private val MarksPerMethod = RowsPerMethod+7+1

	/** No more than this many methods may start with the same two changes. */
	val MaxSameStart = 6

	/** Rows are held in a fixed random order, so that two methods which clash badly are found out within the first few rows compared. */
	private val ShuffledRows = new Random(1).shuffle((0 until RowsPerMethod).toVector).toArray

	/** For each change, where the bell in each place goes to, counting places from zero. */
	private val moves = mutable.Map[PN,Array[Int]]()
	private def movesFor(pn: PN) = moves.getOrElseUpdate(pn, { val r = Row(8).apply(pn); (1 to 8).map(r.placeOf(_)-1).toArray })

	private lazy val rowMethodMusic = MajorRows.rows.map(new MethodSliceMusic().add(_).perSlice.values.sum)

	private def methodMusic(halfLead: List[PN]) =
		halfLead.init.scanLeft(MajorRows.numberOf(Row(8)))((row, pn)=> MajorRows.after(pn)(row)).map(rowMethodMusic).sum

	/** The paths of the seven working bells over a lead, each packed into a number as its first place then a base three digit for every change. */
	private def blueLines(halfLead: List[PN]): Seq[Long] =
	{
		val lead = (halfLead++halfLead.reverse.tail).map(movesFor)
		(1 to 7).map{(start)=>
			var place = start
			lead.foldLeft(start.toLong){(line, move)=>
				val from = place
				place = move(from)
				line*3+place-from+1
			}
		}
	}

	/**
	 * Builds tables of all the methods which fit the plan, using the rules in SectionTables and StalactiteBuilder.
	 * Library methods are left out, other than any which are forced, so tdMajor.csv must be in the working directory.
	 * A full plan needs a heap of about 7GB.
	 */
	def build(plan: AtwPlan, forced: Map[Char,String]) = new MethodTables(plan, findMethods(plan, forced))

	private def findMethods(plan: AtwPlan, forced: Map[Char,String]): Map[Char,Iterable[List[PN]]] =
	{
		val methodLeads = plan.methodLeads
		AtwMethodBuilder.buildCompMusicForRows(methodLeads)
		val stalagmites = new StalagmiteBuilder(methodLeads).stalagmites
		val builder = new StalactiteBuilder(methodLeads, stalagmites)
		{
			override def forceMethods(): Unit =
				for ((letter, halfLead) <- forced)
					forceMethod("C"+methodLeads(plan.letters.indexOf(letter)).pos+" "+halfLead)
		}
		plan.letters.zip(builder.stalactites).map{(p)=>
			val halfLeads = ArrayBuffer[List[PN]]()
			p._2.visitFinishes(Nil, (_, finish)=> halfLeads++= finish.getFinishMethods)
			p._1 -> halfLeads
		}.toMap
	}
}
