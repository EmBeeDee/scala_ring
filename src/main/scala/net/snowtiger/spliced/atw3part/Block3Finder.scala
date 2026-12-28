package net.snowtiger.spliced.atw3part

import net.snowtiger.ringing.{NamedMethod, Perm, Row}
import net.snowtiger.spliced.atw3part.Constants._

import scala.collection.BitSet

/**
 * Finds blocks of three courses, permuted by the Table's part end, which give ATW for a set of
 * two or three methods. For example, consider courses starting from the Wrong 1xx57x86 in a three part which
 * rotates (234). There are three such courses, one in each part; perhaps by varying the method calling in
 * each part we can achieve ATW for a subset of methods. If the methods were CSY, then the three
 * courses CCCCCCC, YYYYYYY, SSSSSSS would trivially give ATW, but might not be true. Mixes like
 * CYSCYSC, YSCYSCY, SCYSCYS could work better, but then again wouldn't give ATW for the front bells.
 * With only two methods, e.g. EL, both problems may be solvable. Note the methods we try have to have
 * the same LH order so as to make whole courses.
 *
 * @author mark
 */
object Block3Finder
{
	//val START = Row("13257486")	// sW
	//val START = Row("14623857")	// sM
	//val START = Row("13245678")	// sH
	//val START = Row("15378264")	// sV
	//val START = Row("16842735")	// s3

	//val START = Row("15678243")	// sV
	val START = Row("16578324")	// sV
	//val START = Row("16853724")	// s3

	val METHODS = List(lessness,london)
	//val METHODS = List(cambridge,superlative,yorkshire)
	val METHOD_NUMS = METHODS.zipWithIndex.toMap
	val PLAIN_PERM = METHODS.head.plainPerm
	val NBELLS = METHODS.head.nbells
	val ATW_REQUIRED = (NBELLS-1)*(NBELLS-1)*METHODS.size
	val partEnd = Perm("13425678")

	var leads = Map[Row,Map[NamedMethod,OnePartLead]]()
	val mx = methodsToTry2of3
	val mx2 = methodsToTry2

	def main(args: Array[String]): Unit = {
		genLeads()
		val start3 = new Row3(START, partEnd).three.toList
		println("ATW required = "+ATW_REQUIRED)
		search(Tuple3("","",""), Tuple3(start3.head, start3.tail.head, start3.last), BitSet(), BitSet(), 0)
		//search2(Tuple2("",""), Tuple2(start3.head, start3.tail.head), BitSet(), BitSet(), 0)
	}

	def search(found: (String,String,String), next: (Row,Row,Row), atw: BitSet, rows: BitSet, music: Int): Unit = {
		for ((m1,m2,m3) <- mx) {
			val l1 = leads(next._1)(m1)
			val l2 = leads(next._2)(m2)
			val l3 = leads(next._3)(m3)
			val newRows = rows++l1.rows++l2.rows++l3.rows
			val f1 = found._1+m1.abbrev
			val f2 = found._2+m2.abbrev
			val f3 = found._3+m3.abbrev
			if (newRows.size==rows.size+3*m1.leadLength) {
				val newMusic = music+l1.music+l2.music+l3.music
				val newAtw = atw++l1.atw++l2.atw++l3.atw
				val n1 = next._1.apply(PLAIN_PERM)
				val n2 = next._2.apply(PLAIN_PERM)
				val n3 = next._3.apply(PLAIN_PERM)
				if (f1.length==7) {
					if (newAtw.size>=ATW_REQUIRED-10) {
						val c = com(f1)+com(f2)+com(f3)
						if (c>=1 && newMusic>=20)
							println(c+" "+newMusic+" "+n1+" "+f1+", "+n2++" "+f2+", "+n3+" "+f3+" "+" atw="+newAtw.size+" "+methodCounts(f2+f1+f3))
					}
				} else {
					search(Tuple3(f1,f2,f3), Tuple3(n1,n2,n3), newAtw, newRows, newMusic)
				}
			}
		}
	}

	/** Only does two parts of the three! */
	def search2(found: (String,String), next: (Row,Row), atw: BitSet, rows: BitSet, music: Int): Unit = {
		for ((m1,m2) <- mx2) {
			val l1 = leads(next._1)(m1)
			val l2 = leads(next._2)(m2)
			val newRows = rows++l1.rows++l2.rows
			val f1 = found._1+m1.abbrev
			val f2 = found._2+m2.abbrev
			if (newRows.size==rows.size+2*m1.leadLength) {
				val newMusic = music+l1.music+l2.music
				val newAtw = atw++l1.atw++l2.atw
				val n1 = next._1.apply(PLAIN_PERM)
				val n2 = next._2.apply(PLAIN_PERM)
				if (f1.length==7) {
					if (newAtw.size>=ATW_REQUIRED-20) {
						val c = com(f1)+com(f2)
						if (c>=1 && newMusic>=10)
							println(c+" "+newMusic+" "+n1+" "+f1+", "+n2++" "+f2+" atw="+newAtw.size+" "+methodCounts(f2+f1))
					}
				} else {
					search2(Tuple2(f1,f2), Tuple2(n1,n2), newAtw, newRows, newMusic)
				}
			}
		}
	}

	def com(s: String) = s.sliding(2).map(ss=>if (ss(0)==ss(1)) 0 else 1).sum
	def methodCounts(s: String) = s.groupBy(c=>c).map(p=> p._1->p._2.size)

	def methodsToTry: Vector[(NamedMethod,NamedMethod,NamedMethod)] = {
		var combs = Vector[(NamedMethod,NamedMethod,NamedMethod)]()
		for (m1 <- METHODS)
			for (m2 <- METHODS)
				for (m3 <- METHODS) {
					if (Set(m1,m2,m3).size==METHODS.size)
						combs = combs :+ (m1,m2,m3)
				}
		combs
	}

	def methodsToTry2of3: Vector[(NamedMethod,NamedMethod,NamedMethod)] = {
		var combs = Vector[(NamedMethod,NamedMethod,NamedMethod)]()
		for (m1 <- METHODS)
			for (m2 <- METHODS)
				if (Set(m1,m2).size==METHODS.size)
					combs = combs :+ (m1,m2,m2)
		combs
	}

	def methodsToTry2: Vector[(NamedMethod,NamedMethod)] = {
		var combs = Vector[(NamedMethod,NamedMethod)]()
		for (m1 <- METHODS)
			for (m2 <- METHODS)
				if (Set(m1,m2).size==METHODS.size)
					combs = combs :+ (m1,m2)
		combs
	}

	case class OnePartLead(method: NamedMethod, lh: Row, atw: BitSet, rows: BitSet, music: Int) {
	}

	private def calcAtw(lh: Row, method: NamedMethod): BitSet = {
		val n = method.nbells-1
		val mn = METHOD_NUMS(method)*n*n
		val atw = (0 until n).map(b => mn+b*n+(lh.placeOf(b+2)-2)).toSet
		BitSet()++atw
	}

	private def genLeads(): Unit = {
		var lh3 = new Row3(START, partEnd)
		var complete = false
		while (!complete) {
			genLeads(lh3)
			lh3 = new Row3(lh3.pick.apply(PLAIN_PERM), partEnd)
			complete = lh3.is(START)
		}
	}

	private def genLeads(lh3: Row3): Unit = {
		for (lh <- lh3.three) {
			for (m <- METHODS) {
				val rows = m.generateLead(lh)
				val rowset = BitSet()++rows.map(rowToInt)
				val atw = calcAtw(lh, m)
				val music = MUSIC.countMusic(rows)
				val newLead = OnePartLead(m, lh, atw, rowset, music)
				val methodMap = leads.getOrElse(lh,Map[NamedMethod,OnePartLead]()) + (m->newLead)
				leads = leads + (lh-> methodMap)
			}
		}
	}

	var rowcount = -1
	var rowMap = Map[Row,Int]()

	def rowToInt(row: Row): Int =
		rowMap.getOrElse(row, addRow(row))

	private def addRow(row: Row): Int = {
		rowcount+= 1
		rowMap+= row->rowcount
		rowcount
	}


}