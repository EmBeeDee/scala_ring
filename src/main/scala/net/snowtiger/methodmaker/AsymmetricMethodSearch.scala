package net.snowtiger.methodmaker

import net.snowtiger.ringing.{PN, Perm, Row}

/**
 * @author mark
 */

object AsymmetricMethodSearch
{
	val nbells = 12
	//val TARGETLHs = List("1274960835", "1527496083", "1496083527", "1960835274", "1083527496", "1835274960")
	val TARGETLHs = Perm("134567890ET2").generateGroupFrom(Row("1T0E89674523"))
	val TARGETLH = TARGETLHs(10)
	val TARGET_BELLPLACES = (1 to nbells).map(TARGETLH.placeOf)
	val LEADLEN = 8
	val RIGHT_PLACE = true
	val LITTLE = true
	val LITTLE_PATH = (1 to LEADLEN/2).toArray ++ (LEADLEN/2 to 1 by -1).toArray
	val PNs = new GoodPn(nbells).oneConsec

	def main(args: Array[String]): Unit = {
		doSearch(new Row(nbells), Nil)
	}

	def doSearch(row: Row, revPns: List[PN]): Unit = {
		if (row==TARGETLH) {
			if (revPns.head!=revPns.last /*&& revPns.head!=PN("10")*/) {
				println(revPns.size+" "+PN.output(revPns.reverse))
			}
		}
		if (revPns.size<LEADLEN) {
			if (!LITTLE || row.placeOf(1)==LITTLE_PATH(revPns.size)) {
				if (prune(row, LEADLEN-revPns.size)) {
					val pns = if (RIGHT_PLACE && revPns.size%2==0) List(PN("-")) else PNs
					for (pn <- pns) {
						if (revPns.isEmpty || pn.acceptableConsecutive(revPns.head)) {
							doSearch(row.apply(pn), pn::revPns)
						}
					}
				}
			}

		}
	}

	def prune(row: Row, dist: Int): Boolean = {
		dist > nbells-1 || (1 to nbells).forall(b=> (row.placeOf(b)-TARGET_BELLPLACES(b-1)).abs<=dist)
	}
}