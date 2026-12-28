package net.snowtiger.special

import net.snowtiger.ringing.{PN, Row}

/**
 * @author mark
 */

object TripleChanges
{
	val pns = List(PN("1"), PN("3"), PN("5"), PN("7"))

	val targets = Set(/*Row("2134567") ,*/ Row("1324567")) //, Row("1243567"), Row("1235467"), Row("1234657"), Row("1234576"))

	val DEPTH = 10

	def main(args: Array[String]): Unit = {
		val rounds = Row(7)
		pns.foreach((pn)=> search(rounds.apply(pn), pn::Nil))
	}

	def search(row: Row, revResults: List[PN]): Unit = {
		if (targets(row))
			println(row+" "+PN.output(revResults.reverse))
		else if (revResults.size<DEPTH)
			pns.filter(_!=revResults.head).foreach((pn)=> search(row.apply(pn), pn::revResults))
	}
}