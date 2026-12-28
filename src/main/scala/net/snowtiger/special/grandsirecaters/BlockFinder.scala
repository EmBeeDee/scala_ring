package net.snowtiger.special.grandsirecaters

import net.snowtiger.ringing.Row

/**
 * @author mark
 */

object BlockFinder
{
	var max4runs = 0

	//val backbells = "978"
	val backbells = "879"

	val printLeads = false

	def main(args: Array[String]): Unit = {
		// , "186794523"
		//findBlocks("23456", "*****", 26, 30)
		//findBlocks("53426", "24365", 18)
		//findBlocks("43256", "***65", 17, 11)
		//findBlocks("34256", "43256", 25, 25)
		//findBlocks("34265", "***6*", 27, 30, List("142365978","169482735", "169482735","168974523", "168974523","167859342", "167859342","165738294", "165738294","163527489", "163527489","162345978", "162345978","164293857", "164293857","189674523", "189674523","157839264", "157839264","123547689", "123547689","124365978", "124365978","126493857", "126493857","189276543", "189276543","157839426", "157839426","134567289", "134567289","136425978", "136425978","132694857", "132694857","139286745", "139286745","138972564", "138972564","137859426", "137859426","135748692", "135748692","164325978", "164325978","129684735", "129684735","128976543", "128976543","127859364", "127859364"))
		//findBlocks("25364", "53264", 27, 20)
		//findBlocks("35264", "52364", 27, 24)

		//findBlocks("24365", "34265", 21, 24, List("146523978","164523978"))
		//findBlocks("23465", "42365", 20, 30, List("134265"+backbells))

		//findBlocks("23465", "***65", 25, 24, List("124365"+backbells, "132465"+backbells, "143265"+backbells))
		//findBlocks("32465", "24365", 22, 20, List("123465978", "134265978", "142365978", "186794523", "142365798"))
		//findBlocks("32465", "24365", 27, 25, List("123465978", "134265978", "142365978", "186794523", "142365798", "198763254"))
		//findBlocks("32465", "***65", 25, 50, List("123465879", "134265879", "142365879"))
		//findBlocks("42365", "34265", 22, 20, List("124365978", "132465978", "143265978", "186794523", "142365798"))

		findBlocks("42365", "34265", 22, 39, List("123465879", "124365879", "132465879", "143265879"))
		//findBlocks("32465", "24365", 29, 58, List("123465879", "134265879", "142365879"))
		//findBlocks("32465", "24365", 26, 20, List("123465978", "134265978", "142365978", "126435978", "164325978", "134562978", "123456978", "162748593", "168975432"))
		//findBlocks("42365", "23465", 26, 24, List("124365978", "132465978", "143265978"))

		//findTurningCourses("98465723", "***65978", 9, 0)
		//findTurningCourses("35247896", "23465978", 11, 10)
		//findTurningCourses("52397468", "***65978", 10, 0)

		println("Max 4runs found: "+max4runs)
	}

	val courseEnd = Row("******BBB")
	val goodCourseEnd = Row("******"+backbells)

	def findBlocks(start: String, end: String, maxLeads: Int, minRuns: Int): Unit =
		findBlocks(start, end, maxLeads, minRuns, Nil)

	def findBlocks(start: String, end: String, maxLeads: Int, minRuns: Int, excludedRows: List[String]): Unit = {
		val startLH = makeLH(start)
		val endLH = makeLH(end)

		def isGoodCourseEnd(lh: Row) = {
			val maskedFront = lh.maskFrontBells(6)
			maskedFront.maskBackBells(3,'B')!=courseEnd || maskedFront==goodCourseEnd
		}

		def find(block: Grandsire.Block): Unit = {
			if (block.canBeExtendedWithCoursingTenors && isGoodCourseEnd(block.end)) {
				if (block.size>0 && block.reached(endLH) && block.music.counts("4runs")._2>=minRuns) {
					val runs4 = block.music.counts("4runs")._2
					if (runs4>max4runs) { max4runs = runs4 }
					if (printLeads) block.printLeads() else block.printCourses()
				} else if (block.size<maxLeads) {
					find(block.add(Grandsire.PLAIN))
					find(block.add(Grandsire.BOB))
					find(block.add(Grandsire.SINGLE))
				}
			}
		}

		find(new Grandsire.Block(startLH, excludedRows.map(Row(_)).toSet))
	}

	private def makeLH(frontFive: String) = Row("1"+frontFive+backbells)

	def findTurningCourses(start: String, end: String, maxLeads: Int, minRuns: Int): Unit =
		findTurningCourses(start, end, maxLeads, minRuns, Nil)

	def findTurningCourses(start: String, end: String, maxLeads: Int, minRuns: Int, excludedRows: List[String]): Unit = {
		val startLH = Row("1"+start)
		val endLH = Row("1"+end)

		def find(block: Grandsire.Block): Unit = {
			if (block.isTrue) {
				if (block.size>0 && block.reached(endLH) && block.music.counts("4runs")._2>=minRuns) {
					if (printLeads) block.printLeads() else block.printCourses()
				} else if (block.size<maxLeads) {
					find(block.add(Grandsire.PLAIN))
					find(block.add(Grandsire.BOB))
					find(block.add(Grandsire.SINGLE))
				}
			}
		}

		find(new Grandsire.Block(startLH, excludedRows.map(Row(_)).toSet))
	}

}