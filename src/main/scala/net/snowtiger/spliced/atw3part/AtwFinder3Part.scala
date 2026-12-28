package net.snowtiger.spliced.atw3part

import net.snowtiger.ringing.{NamedMethod, Perm, Row}
import net.snowtiger.spliced.atw3part.Constants._

import scala.collection.{BitSet, mutable}

/**
 * @author mark
 */

object AtwFinder3Part
{
	val MIN_LENGTH = 36
	val PRINT_DEAD_ENDS = false
	var nFound = 0

	val partEnd = Perm("13425678")
	val lengthTarget = 4416
	val methods = List(yorkshire, cambridge, superlative, bristol, cornwall)
	val tables = new Tables(lengthTarget, methods, partEnd, 4, true, None, false, false)
	var nodeMap = tables.nodeMap

	def main(args: Array[String]): Unit = {
		//excludeNodesFalseWithExtras(List("13257486"->"CCCCCCC", "14357286"->"SSSSSSS", "12457386"->"YYYYYYY"))
		//excludeNodesFalseWithExtras(List("14623857"->"CCCCCCC", "12634857"->"YYYYYYY", "13642857"->"SSSSSSS"))
		//excludeNodesFalseWithExtras(List("13245678"->"EELEELL", "14325678"->"LEELEEL", "12435678"->"LLEELEE"))
		//excludeNodesFalseWithExtras(List("15378264"->"ELEELEL", "15478362"->"ELELELE", "15278463"->"LELELEL"))
		//excludeNodesFalseWithExtras(List("16842735"->"CCCCCCC", "16823745"->"SSSSSSS", "16834725"->"YYYYYYY"))
		//excludeNodesFalseWithExtras(List("16842735"->"ELEELEL", "16823745"->"ELELELE", "16834725"->"LELELEL"))

		//excludeNodesFalseWithExtras(List("15678243"->"ELLEELE", "15678324"->"EELLEEL", "15678432"->"LEELLEL"))
		excludeNodesFalseWithExtras(List("15678243"->"LLLEEEL", "15678324"->"EELLLEE", "15678432"->"EEEELLL"))
		standardSearch()
		//searchWithNegativeCourse()
	}

	def standardSearch(): Unit = {
		val nodes = nodeMap.values.flatten.toSet
		val fromRounds = nodes.filter(_.hasRounds)
		println("Search from "+fromRounds.size+" potential nodes from rounds")
		var c = 0
		fromRounds.foreach(n => {
			c+= 1
			println(c+" search from "+n)
			search2(new Touch(n, tables), nodes)
		})
	}

	def searchWithNegativeCourse(): Unit = {
		val nodes = nodeMap.values.flatten.toSet
		val negativeList = nodes.filter(!_.start.pick.positive).toList.sortBy(n=> -n.music)
		for (negative <- negativeList) {
			val fromRounds = nodes.filter(_.hasRounds).filter(_.goodWith(negative))
			if (!fromRounds.isEmpty) {
				println("Including negative node "+negative.shortString)
				nodeMap = nodeMap.view.mapValues(_.filter(_.goodWith(negative))).toMap
				println("Searching from "+fromRounds.size+" nodes with rounds")
				val t = System.currentTimeMillis()
				val touch = new Touch(negative, tables)
				fromRounds.foreach(n => search(touch.extend2(n, n.start)))
				println("Search found "+nFound+" touches, complete in "+(System.currentTimeMillis()-t)/1000+"s")
				println()
			}
		}
	}

	def search(touch: Touch): Unit = {
		val next = touch.next
		if (touch.start==next) {
			print("Round block: ",touch)
		}
		else {
			nodeMap.get(next).foreach{avail=>
				val extensions = avail.flatMap(touch.extend)
				if (extensions.isEmpty) {  if (PRINT_DEAD_ENDS) print(" Dead end: ",touch)  }
				else if (touch.length<lengthTarget) extensions.foreach(search)
			}
		}
	}

	def search2(touch: Touch, nodesLeft: Set[Node]): Unit = {
		if (touch.start==touch.next) {
			output2("Round block: ",touch, nodesLeft)
		} else {
			val (potentialNext, other) = nodesLeft.partition(_.start==touch.next)
			val newTouches = potentialNext.flatMap(touch.extend)
			if (!newTouches.isEmpty) {
				val newNodesLeft = other.filter(_.falseLeads.intersect(touch.leads).isEmpty)
				newTouches.foreach(t=> search2(t, newNodesLeft))
			}
		}
	}

	def output(prefix: String, touch: Touch): Unit = {
		if (touch.completeAtw || touch.length>=MIN_LENGTH) {
			val nodesLeft = touch.nodesLeft
			println(prefix+touch+" "+nodesLeft.size+" nodes left")
			nFound+= 1
		}
	}

	def output2(prefix: String, touch: Touch, nodesLeft: Set[Node]): Unit = {
		if (touch.completeAtw || touch.length>=MIN_LENGTH) {
			if (touch.revNodes.exists(_.nb.coursingOrder.contains(linkedCO)))
				//print("*** ")
			println(prefix+touch)
			//println(prefix+touch+" "+nodesLeft.size+" nodes left")
			nFound+= 1
		}
	}

	var linkedCourse: Row = null
	var linkedCO: String = null

	private def excludeNodesFalseWithExtras(extras: List[Tuple2[String,String]]): Unit = {
		val requiredCallPos = Row(extras.head._1).placeOf(NBELLS)
		linkedCourse = Row(extras.head._1).apply(Perm("12435678"))
		linkedCO = linkedCourse.coursingOrder(PB_PERM)

		var extraRows = Set[Row]()
		for (extra <- extras) {
			val lh = Row(extra._1)
			val methods = extra._2.map(findMethod).toList
			println("Generating rows for course "+lh+" "+extra._2)
			extraRows++= genRowsForExtraCourse(lh, methods)
		}
		val row3set = BitSet()++extraRows.map(new Row3(_, partEnd)).map(tables.row3ToInt)

		def containsCallingPosition(node: Node, cp: Int) = {
			_containsCallingPosition(node,cp) && (cp!=3 || _containsCallingPosition(node, 4))
		}
		def _containsCallingPosition(node: Node, cp: Int) = {
			node.nb.revLeads.tail.exists(l=> l.plain.pick.placeOf(NBELLS)==cp && l.method.leadheadPN.isPlace(2))
		}
		def trueNode(node: Node) = {
			if (node.nb.revLeads.forall(_.rows.intersect(row3set).isEmpty)) {
				if (node.nb.coursingOrder.contains(linkedCO)) containsCallingPosition(node, requiredCallPos)
				else true
			}
			else false
		}

		println("Excluding nodes false against extras...")
		val sizeBefore = nodeMap.values.map(_.size).sum
		nodeMap = nodeMap.view.mapValues(_.filter(trueNode)).filter(!_._2.isEmpty).toMap
		val sizeAfter = nodeMap.values.map(_.size).sum
		println("Done, "+(sizeBefore-sizeAfter)+" nodes removed")
	}


	private def findMethod(abbrev: Char): NamedMethod = abbrev match {
		case 'E' => lessness
		case 'L' => london
		case 'C' => cambridge
		case 'S' => superlative
		case 'Y' => yorkshire
		case _ => throw new Exception("Unknown method: "+abbrev)
	}

	private def genRowsForExtraCourse(from: Row, methods: List[NamedMethod]): Set[Row] = {
		val rows = mutable.Buffer[Row]()
		var lh = from
		for (m <- methods) {
			lh = m.generateLead(lh, rows)
		}
		rows.toSet
	}
}