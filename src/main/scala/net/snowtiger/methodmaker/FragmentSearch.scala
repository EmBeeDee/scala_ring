package net.snowtiger.methodmaker

import net.snowtiger.ringing.{NamedMethod, PN, Row}

/**
 * @author mark
 */

object FragmentSearch
{
	val goodPN = new GoodPn(12)
	val pns = PN("34")::PN("12")::goodPN.noConsec
	//val pns = goodPN.oneConsec

	val pattern = List("1234567890ET", "21**********", "12**********", "21**********",
		"2314********", "3241********", "3214********", "2341658709TE").map(Row(_))
	val prefixPn = ""
	val suffixPn = ".1T-12-1T-12.369T.10.38.16-9T-12.30.1T"

	/*
	val pattern = List("2436587910ET", "********01TE", "********10ET", "********01TE",
		"*********T1E", "**********E1", "**********1E", "243658709TE1").map(Row(_))
	val prefixPn = "34-3T.16-56-3T.14-7T.10.36-90.3T."
	val suffixPn = ".ET"
	 */
	val lhPn = "1T"

	val bristol = NamedMethod("Bristol", 12, "x5Tx14.5Tx5T.36.14x7T.58.16x9T.70.18x18.9Tx18x1T", "1T")				// j
	val avon = NamedMethod("Avon", 12, "x5x4.5x5.30.4x70.1.36x9.30.8x8.9x8x1", "1T")
	val zanussi = NamedMethod("Zanussi", 12, "-5T-14.5T-12.3T.14-12.5T.16-16.7T.58-18.9T-18-9T", "1T")			// j2
	val snowtiger = NamedMethod("Snow Tiger", 12, "3x5.4x5x3x2x1xEx0x8x9.8x0.E", "12")

	val orion = NamedMethod("Orion", 12, "36-7T.18-9T.50.36.14-1470.5T.16-9T.30.18-14.3T.50.14-1T", "1T")	// m
	val rigel = NamedMethod("Rigel", 12, "36-7T.18-9T.50.36.14-1470.5T.14.36.9T.10.58-16.7T.16.70.16.ET", "1T")
	val strathclyde = NamedMethod("Strathclyde", 12, "36-56.14.5T-5T.36-14-3T.16-16.3T.16-16.3T.16-16.3T", "1T")

	val alphaZero = NamedMethod("Alpha Zero", 12, "3T-5T.14-12-3T.14-7T.10.36-90.3T.18-12.367T.1458-90.1T", "12")	// b
	val oumuamua = NamedMethod("'Oumuamua", 12, "-3T-147T-12.5T.18.34.78-1T-12-1450.38.16.38.1T.70-18.ET", "1T")	// j2
	val snowfish = NamedMethod("Snowfish", 12, "34-3T.16-56-3T.14-7T.10.36-90.3T.18-12.367T.1458-90.ET", "1T") // l
	val gabriel = NamedMethod("Gabriel", 12, "-3T-14.5T-12.3T.14-7T.38.16-9T.70.18-18.9T-18-1T", "1T")			// m

	val snowtweak1 = NamedMethod("var2", 12, "34-3T.16-56-3T.14-7T.10.36-90.3T.16.38.12.9T.58-1470.ET", "1T")
	val snowtweak2 = NamedMethod("var3", 12, "34-3T.16-56-3T.14-7T.10.36-90.3T.18-12.369T.14.78.50.ET", "1T")
	val oort = NamedMethod("OortCloud", 12, "34-5T.16-56-3T.12-7T.30-9T.36.1T-18-9T.18-90.1T", "1T")

	val alan1 = NamedMethod("Alan1", 12, "3-5.8-2.58.3.4-47.30.6-9.50.8.36-7.30.8-9", "12")
	val alan2 = NamedMethod("Alan2", 12, "3-5.4-2-1-4.7.30.6-9.50.8.36-7.30.8-9", "12")
	val alan3 = NamedMethod("Alan3", 12, "3-5.8-2.58.30.4-470.3.6-9.50.8.36-7.30.8-E", "12")
	val alan4 = NamedMethod("Alan4", 12, "x5.70.4x270.5.6x4x5.4x49.50.8.36x7.30.8xE", "1T")
	val alan5 = NamedMethod("Alan5", 12, "x3.70.4x270.5.6x2.7.8x6.9.70.8.36x7.30.8xE", "1T")


	val toPrint = List(bristol, avon, zanussi, snowtiger, snowfish, oumuamua, alphaZero, gabriel,
		orion, rigel, strathclyde, alan1, alan2, alan3, alan4, alan5)

	def main(args: Array[String])
	{
		toPrint.foreach(m=> println(MethodSearchStats(m).stats))

		search(pattern.head, pattern.tail, Nil, 0)
	}

	def search(curr: Row, patternLeft: List[Row], revPN: List[PN], adj: Int): Unit =
	{
		def tryNext(pn: PN): Unit =
			if (pn!=revPN && GoodPn.isAllowableConsecutivePn(pn, revPN))
			{
				val next = curr.apply(pn)
				if (next.matches(patternLeft.head))
					search(next, patternLeft.tail, pn::revPN, adj+pn.nConsecutives)
			}
		if (patternLeft.isEmpty)
		{
			if (adj<=2)
			{
				val m = NamedMethod("Solution", 12, prefixPn+PN.output(revPN.reverse)+suffixPn, lhPn)
				println(adj+" "+MethodSearchStats(m).stats)
				//println(adj + " " + PN.output(revPN.reverse))
			}
		}
		else
			pns.foreach(tryNext)
	}
}