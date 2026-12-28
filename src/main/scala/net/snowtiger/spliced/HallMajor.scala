package net.snowtiger.spliced

import net.snowtiger.ringing.NamedMethod
import net.snowtiger.spliced.composition.Composition
import net.snowtiger.spliced.generator.SplicedGenerator
import net.snowtiger.spliced.score._
import net.snowtiger.spliced.search.SearchDefinitionBase

/**
 * @author mark
 */

object HallMajor extends SplicedGenerator with SearchDefinitionBase
{
	val bristol = NamedMethod("Bristol", 8, "-58-14.58-58.36.14-14.58-14-18", "18")				// mx, cps
	val cornwall = NamedMethod("O Cornwall", 8, "-56-14-56-38-14-58-14-58", "18")						// l, cps
	val deva = NamedMethod("Deva", 8, "-58-14.58-58.36-14-58-36-18", "18")								// j, G
	val lessness = NamedMethod("E Lessness", 8, "-38-14-56-16-12-58-14-58", "12") 					// f, B
	val superlative = NamedMethod("Superlative", 8, "-36-14-58-36-14-58-36-78", "12") 		// b, E
	val yorkshire = NamedMethod("Yorkshire", 8, "-38-14-58-16-12-38-14-78", "12")					// b, B
	val london = NamedMethod("London", 8, "38-38.14-12-38.14-14.58.16-16.58", "12" )		// f, BD
	val cambridge = NamedMethod("Cambridge", 8, "-38-14-1258-36-14-58-16-78","12")

	val calling2 = "B WWBM BH WBBBBH B W"
	val calling3 = "MMH BBBBMHH BBMH W"

	val calling = calling2

	val methods = List(deva, london, superlative, cambridge, yorkshire, lessness, cornwall, bristol)
	override val seed = Some("T 5088 8-Spliced (Score=8002699, COM=126, LR=3, ATW=304, music=225/66/45/24/0/0, LWM=95)  EOOC-SS EC-YCLCY-DD D-BO L-ES YS-D- CYLDS-B EOOY-DDC-SE-BEE EOB-OO- LOB-BL-E B(18/22) C(18/13) D(21/25) E(27/91) L(15/3) O(27/38) S(18/26) Y(15/7)  (LTLM=16, LA=21, homes=9)")
	def scoreFn(comp: Composition) = musicFinder2(comp)

	override lazy val musicDefs = Array(new StandardMajorMusic(), new Music56Rollup(), new MusicLB(5), new Music65Rollup(), new MusicQueens(), new MusicQueensRow)

	def generate() = greedy(this)

	def musicFinder2(comp: Composition) =
	{
		val sf = ScoreFactory(comp)
		comp.methodsUsed.size*1000000 +
				sf.strictLenScore -
				70*comp.falseScore +
				12*(sf.balanceScore)+1*(sf.atwScore) +
				(5*sf.music(0)+10*sf.music(1)+2*sf.music(2)) -
				20*sf.longestNoComRun -
				/* (if (comp.com>12) 25*(comp.com-12) else 0) - */
				5*(comp.longestAbsence)-10*comp.leadsToLastMethod -
				1*comp.leadsWithoutMusic
	}


}