package net.snowtiger.spliced

import net.snowtiger.ringing.{Music, NamedMethod}
import net.snowtiger.spliced.composition.Composition
import net.snowtiger.spliced.generator.SplicedGenerator
import net.snowtiger.spliced.score._
import net.snowtiger.spliced.search.SearchDefinitionBase

/**
 * @author mark
 */

object RoyalQuarter extends SplicedGenerator with SearchDefinitionBase
{
	val bristol = NamedMethod("Bristol", 10, "x50x14.50x50.36.14x70.58.16x16.70x16x10", "10")						// g
	val yorkshire = NamedMethod("Yorkshire", 10, "x30x14x50x16x1270x38x14x50x16x90", "12")							// b
	val triton = NamedMethod("Triton", 10, "30x30.14x12x10x12x50.14x14.70.16x18.90", "12")							// f
	val halloween = NamedMethod("Halloween A", 12, "-30-14-1250-36.14.70.12.58.36-14.70.58-16-90", "12")	// b
	val littleport = NamedMethod("LittlePort", 10, "x50x14.50x50.36.14x14.50x14x18", "10")							// m
	val london3 = NamedMethod("London no.3", 10, "30-30.14-12-30.14-14.50.16-16.70.14.58.14.90", "12")	// f

	// T 1320 3-Spliced (Score=3002462, COM=16, LR=9, ATW=183, music=216/12/34/0, LWM=5)  BBBBBBBBB-T- T-TTY-B-T- YT-T YT-YBYY-TTY-Y-T- TTY- B(11/144) T(13/42) Y(9/30)  (LTLM=13, LA=13, homes=5, balance=69%)
	// T 1320 3-Spliced (Score=3000654, COM=16, LR=9, ATW=166, music=231/18/37/0, LWM=4)  BBBBBBBBB-L- L-LLY-B-L- BBL-BL-L L-B L-Y-YBBYB- BL- B(18/195) L(11/17) Y(4/19)  (LTLM=13, LA=13, homes=6, balance=22%)
	val calling1 = "WH MMWH WW MMWHH"
	// T 1320 3-Spliced (Score=3002254, COM=15, LR=5, ATW=163, music=157/4/17/2, LWM=4)  TY-YTT-T- TTY- T-YBBYBB-B-T- T-TTY-B-YTT-T- TTY- YT-T- B(6/35) T(18/76) Y(9/46)  (LTLM=11, LA=11, homes=6, balance=33%)
	val calling2 = "WWHH MMWH MMWWHH WH"
	// T 1480 3-Spliced (Score=3002250, COM=17, LR=8, ATW=172, music=237/15/37/0, LWM=7)  BBBBBBBB- YTT- TY-T- YTT- YT-T YT-T- YTT- T-TTY-B-T- T-TTY-B B(10/140) T(19/54) Y(8/43)  (LTLM=9, LA=23, homes=9, balance=42%)
	val calling3 = "HH WHH WWHH MMWH MM"
	// T 1320 3-Spliced (Score=3002340, COM=20, LR=5, ATW=150, music=190/10/33/0, LWM=6)  TY-T- T-TTY-B-T- YT-T T-TTY-B-YBBYBB-T- YT-T YT-T- TTY- B(6/64) T(18/67) Y(9/59)  (LTLM=7, LA=11, homes=7, balance=33%)
	val calling4 = "WH MMWH W MMWWH WWHH"
	// T 1360 3-Spliced (Score=3002270, COM=22, LR=5, ATW=153, music=182/3/39/9, LWM=4)  TY-T YT-T- TTY- T-YT T-TY- T-B-YBBYB- YTT- T-TTY-B-T T-B-T- B(6/66) T(19/62) Y(9/54)  (LTLM=16, LA=16, homes=9, balance=31%)
	val calling5 = "WWHH MMH MWHH MMW MWH"
	val calling6 = "WWHH MMW MWWHH WH MWH"
	val calling7 = "HH MMHH WH WWH MW M"
	val calling8 = "WH MMWWHH MMH MW MWWHH"
	val calling9 = "H W MMH MW MHH MW M"
	val calling10 = "H W MMH MW MH WWH MM"
	val calling11 = "WH MMWW MH W MH WWH"
	// T 1320 3-Spliced (Score=3002564, COM=18, LR=10, ATW=186, music=272/14/63/10, LWM=2)  TTTTTTTT'T' T'B'YBBYB- YTYBYY-B-YBYY-Y'YBBYB' B(10/100) T(11/111) Y(12/61)  (LTLM=11, LA=16, homes=3, balance=83%)
	// T 1320 3-Spliced (Score=3002564, COM=16, LR=9, ATW=189, music=272/14/66/8, LWM=2)  BBBBBBBBB'L' L'Y'YBYYLB- L-LY YL-L L-B'YLYYYLY' B(12/169) L(10/37) Y(11/66)  (LTLM=11, LA=11, homes=5, balance=83%)
	val calling12 = "W'H' M'W'H MW MW'H'"
	// T 1320 3-Spliced (Score=3003145, COM=16, LR=9, ATW=194, music=286/10/78/8, LWM=1)  BBBBBBBBB'L' L'Y'YBYYLB' L'B-YYYLYY-L- LLY- L'LY' B(12/170) L(10/50) Y(11/66)  (LTLM=11, LA=14, homes=5, balance=83%)
	val calling13 = "W'H' M'W'H' M'WWHH M'H'"
	val calling = calling13

	//val methods = List(bristol, littleport)
	//val methods = List(bristol, yorkshire, triton)
	val methods = List(bristol, yorkshire, london3)

	//override val seed: Option[String] = Some("T 1320 3-Spliced (Score=3002490, COM=19, LR=9, ATW=152, music=315/16/85/8, LWM=0)  BBBBBBBBB'L' L'B'YBYYLB- L-B-YBBYBB L-B'YBBYB' B(21/252) L(5/14) Y(7/49)  (LTLM=12, LA=12, homes=4, balance=23%)")

	def generate() = reanneal(this)

	def scoreFn(comp: Composition) = musicScore(comp)


	override lazy val musicDefs: Array[Music] = Array(new MusicCompLib(), new Music56Rollup(), new MusicLB(4), new Music65Rollup())

	def musicScore(comp: Composition) =
	{
		comp.methodsUsed.size*1000000 +
				-20*comp.falseScore +
				//-10*preferMethodIncidence(comp, bristol, 3) +
				10*ScoreFactory.balanceScore(comp) +
				4*comp.music(0) +
				1*comp.leadsWithoutMusic +
				//-comp.longestNoComRun*comp.longestNoComRun +
				3*strictLenScore(comp)
	}

	def preferMethodIncidence(comp: Composition, method: NamedMethod, desiredLeads: Int) =
	{
		val nLeads = comp.methodCounts(List(method))(0)
		val diff = nLeads-desiredLeads
		diff*diff
	}

	val maxLen = 1344

	def strictLenScore(comp: Composition) =
	{
		val length = comp.length
		if (length<1250)
			(length-1260)/2
		else if (length>maxLen)
			(maxLen-length)/2
		else
			0
	}

	/*override def acceptNode(node: Node, leads: List[Lead]): Boolean = {
		!leads.exists(l => l.method==bristol && l.startLH.placeOf(10)<8)
	}*/
}
