package net.snowtiger.spliced.atw3part

import net.snowtiger.ringing.{NamedMethod, PN, Perm, Row}
import net.snowtiger.spliced.atw3part.Constants._

import scala.collection.BitSet
import scala.collection.immutable.ListMap


/**
 * @param comLevel 0 means no COM within a node; 1 means any COM; 2 means we must have a change per lead;
 *                 3 means either no COM, or must have CPL; 4 means a max of two methods per node, but any COM.
 * @param completeCoursesOnly means only round blocks are produced, i.e. those where the (plained)
 *                            finishing leadhead equals the start leadhead.
 * @param sevenLeadOnly means only seven-lead courses are produced; if set in conjunction with
 *                      {@code completeCoursesOnly} then you'll only get full courses (but note
 *                      these may be repeated from each calling positions, e.g. W->W M->M and H->H).
 * @author mark
 */
class Tables(val desiredLength: Int, val methods: List[NamedMethod], val partEnd: Perm,
						 val comLevel: Int, val positiveOnly: Boolean, val extraNegative: Option[String],
						 val completeCoursesOnly: Boolean, val sevenLeadOnly: Boolean)
{
	val METHODSET = methods.toSet
	val METHODNUMS = methods.zipWithIndex.toMap

	val UNAFFECTED = (2 to NBELLS).filter(b=> Row(partEnd.perm).placeOf(b)==b).toList
	val UNAFFECTED_ATW_POS = UNAFFECTED.zipWithIndex.toMap
	println("Part end "+partEnd+" unaffected "+UNAFFECTED.mkString(""))

	val ATW_TARGET = methods.size*UNAFFECTED.size*(NBELLS-1)
	val LENGTH_TARGET = desiredLength/methods(0).leadLength/3
	val REQUIRED_ATW_PER_LEAD: Double = (ATW_TARGET+0.999)/LENGTH_TARGET
	val CURRENT_ATW_TARGET = methods.size*UNAFFECTED.size*(methods(0).nbells-1)

	val startTime = System.currentTimeMillis()
	var row3count = -1
	var row3Map = Map[Row3,Int]()
	var rowLookup = Map[Int,Row]()
	var leadCount = -1
	val lhMap: Map[Row,Row3] = generateLeadHeads()
	val lhs: Set[Row3] = lhMap.values.toSet
	var uselessCallingPositions = Set[Row3]()
	val leadMap: Map[(Row3,NamedMethod),Lead] = generateLeads()
	val nodeBuilders: Map[Row3, Set[NodeBuilder]] = generateNodes()
	val nodeMap: Map[Row3, Set[Node]] = populateNodes()

	def row3ToInt(row3: Row3): Int =
		row3Map.getOrElse(row3, addRow3(row3))

	private def addRow3(row3: Row3): Int = {
		row3count+= 1
		row3Map+= row3->row3count
		rowLookup+= row3count->row3.pick
		row3count
	}

	private def allowedCHs: Set[Row] = {
		if (!positiveOnly) Row.generateAll(5).map(_.shift(1).extendTo(NBELLS)).toSet
		else {
			val positive = Row.generateAll(5).filter(_.positive).map(_.shift(1).extendTo(NBELLS)).toSet
			positive//++(new Row3(Row("13247856")).three)
			//++(new Row3(Row("12346578")).three)
		}
	}

	private def generateLeadHeads(): Map[Row,Row3] = {
		print("Building lead heads...")
		val lhs = allowedCHs.flatMap(ch=> generateCourse(ch, PB_PERM))
		println(" "+lhs.size)
		lhs.map(lh => Tuple2(lh, new Row3(lh, partEnd))).toMap
	}

	private def generateCourse(ch: Row, leadPerm: Perm): Set[Row] = {
		var course = Set[Row](ch)
		var lh = ch.apply(leadPerm)
		while (lh!=ch) {
			course = course+lh
			lh = lh.apply(leadPerm)
		}
		course
	}

	private def generateLeads(): Map[(Row3,NamedMethod),Lead] = {
		println(lhs.size+" distinct 3-part LHs")
		print("Building leads...")
		val leads = lhs.map(lh=> methods.map(m=> (lh,m))).flatten.map(p=> (p, makeLead(p._1, p._2))).toMap
		println(" "+leads.size+" (row3 count now "+row3count+")")
		print("Populating lead false tables...")
		val allLeads = leads.values.toSet
		allLeads.foreach(_.populate(allLeads))
		println()
		leads
	}

	private def makeLead(lh: Row3, method: NamedMethod): Lead = {
		val lhRow = lh.pick
		val rows = method.generateLead(lhRow)
		val le = rows.last
		val plained = le.apply(method.leadheadPN)
		val bobbed = le.apply(PN("14"))
		val bobbed3 = new Row3(bobbed, partEnd)
		// If it's a useless calling position (only affects the working bells), scrub it out
		if (bobbed3==new Row3(plained, partEnd)) uselessCallingPositions+= bobbed3
		// Also useless if it's a negative course and its not a Before - given we intend to
		// single in whole courses, only need to generate a node from one calling position
		if (positiveOnly && !lhRow.positive && lh.isCallingPosition(uselessCallingPositions) && lhRow.placeOf(NBELLS)!=3)
			uselessCallingPositions+= lh
		val row3s = rows.map(r => new Row3(r, partEnd))
		val atw = calcAtw(lhRow, method)
		val music = row3s.map(_.music).sum
		leadCount+= 1
		Lead(leadCount, method, row3s.head, atw, BitSet()++row3s.map(row3ToInt).toSet,
			new Row3(plained, partEnd), lhMap.get(bobbed).filter(_.isCallingPosition(uselessCallingPositions)), music)
	}

	private def calcAtw(lh: Row, method: NamedMethod): BitSet = {
		val n = method.nbells-1
		val mn = METHODNUMS(method)*UNAFFECTED.size*n
		val atw = UNAFFECTED.map(b => mn+(UNAFFECTED_ATW_POS(b)*n)+(lh.placeOf(b)-2)).toSet
		BitSet()++atw
	}

	def atwString(atw: BitSet): String = {
		val n = NBELLS-1
		val mn = UNAFFECTED.size*n

		def atwForBell(bell: Int, atwForMethod: BitSet): BitSet = {
			val b = UNAFFECTED.indexOf(bell)
			atwForMethod.filter(x=> x/n==b).map(x=> x%n)
		}

		def atwForMethod(methodN: Int): BitSet = atw.filter(x=> x/mn==methodN).map(x=> x%mn)

		def perBellMap(atwForMethod: BitSet): Map[Int,BitSet] = {
			new ListMap()++UNAFFECTED.map(b=> (b, atwForBell(b,atwForMethod)))
		}

		val perMethodPerBell: Map[String, Map[Int,BitSet]] = new ListMap()++
				METHODNUMS.map(p=> Tuple2(p._1.abbrev, perBellMap(atwForMethod(p._2))))

		def atwMissing: String = {
			if (atw.size==CURRENT_ATW_TARGET) "***"
			else if (atw.size+10<CURRENT_ATW_TARGET) ""
			else {
				val fullAtw = BitSet()++(0 until NBELLS-1)
				val remaining = perMethodPerBell.view.
						mapValues(_.view.mapValues(fullAtw--_).filter(!_._2.isEmpty)).filter(!_._2.isEmpty)
				" "+remaining.map(p=> p._1 + p._2.map(q=> ""+q._1+":"+q._2.toList.map(_+2).mkString).mkString(",")).mkString(" ")
			}
		}

		val atwStr = perMethodPerBell.map(p=> p._1+p._2.view.map(q=> ""+q._2.size).mkString).mkString(" ")
		atwStr + " " + atw.size + atwMissing
	}

	private def generateNodes(): Map[Row3, Set[NodeBuilder]] = {
		val startLeads = lhs.filter(_.isCallingPosition(Set()))
		println(startLeads.size+" distinct starting leads")
		print("Building nodes...")
		val nodes = startLeads.map(lh=> (lh, generateNodes(lh))).toMap
		println(" "+nodes.values.flatten.size)
		nodes
	}

	private def generateNodes(lh: Row3): Set[NodeBuilder] = {
		METHODSET.flatMap(m=> generateNodes(lh, m))
	}

	private def generateNodes(lh: Row3, method: NamedMethod): Set[NodeBuilder] = {
		val firstLead = leadMap(Tuple2(lh, method))
		val first = new NodeBuilder(firstLead)
		generateNodesFrom(first)
	}

	private def generateNodesFrom(current: NodeBuilder): Set[NodeBuilder] = {
		var nodes = Set[NodeBuilder]()
		if (current.isRoundBlock) {
			if (current.isAtCall || (positiveOnly && current.isNegative))
				if (current.isCompleteCourse || !sevenLeadOnly)
					nodes+= current
		} else {
			if (current.isAtCall && !completeCoursesOnly) nodes+= current
			var allowedMethods = METHODSET
			// 0 means no COM within a node; 1 means any COM; 2 means we must have a change per lead;
			// 3 means either no COM, or must have CPL; 4 means a max of two methods per node, but any COM.
			if (comLevel==0) allowedMethods = Set(current.lastMethod)
			else if (comLevel==2) allowedMethods-= current.lastMethod
			else if (comLevel>3) {
				if (current.revLeads.size>1) {
					if (comLevel==3) {
						if (current.revLeads.forall(_.method==current.lastMethod)) {
							allowedMethods = Set(current.lastMethod)
						} else {
							allowedMethods-= current.lastMethod
						}
					} else if (comLevel==4) {
						allowedMethods = current.revLeads.map(_.method).toSet
					}
				}
			}
			for (m <- allowedMethods) {
				val lead = leadMap(Tuple2(current.nextPlainLH, m))
				val maybeNext = current.add(lead)
				nodes = nodes++maybeNext.toSet.flatMap(generateNodesFrom)
			}
		}
	  nodes
	}

	private def populateNodes(): Map[Row3, Set[Node]] = {
		println("Populating nodes...")
		val t = System.currentTimeMillis()
		val nodes = nodeBuilders.view.mapValues(_.map(nb=> new Node(nb))).toMap
		println("Table build complete in "+time(startTime))
		nodes
	}

	def time(start: Long): String = {
		val totalMs = System.currentTimeMillis() - start
		""+(totalMs/1000)+"s"
	}
}