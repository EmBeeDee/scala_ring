package net.snowtiger.spliced

import net.snowtiger.ringing.{CompositeMusic, NamedMethod}
import net.snowtiger.spliced.composition._
import net.snowtiger.spliced.generator.SplicedGenerator
import net.snowtiger.spliced.score._
import net.snowtiger.spliced.search.SearchDefinitionBase

/**
 * @author mark
 */

object KippinRoyal extends SplicedGenerator with SearchDefinitionBase
{
	val bristol = NamedMethod("Bristol", 10, "x50x14.50x50.36.14x70.58.16x16.70x16x10", "10")						// g
	val triton = NamedMethod("Triton", 10, "30x30.14x12x10x12x50.14x14.70.16x18.90", "12")							// f
	val london3 = NamedMethod("London no.3", 10, "30-30.14-12-30.14-14.50.16-16.70.14.58.14.90", "12")							// f
	val superlative = NamedMethod("Superlative No.2", 10, "x38x1478x70x38x1470x38x14x3470x38x90", "12")	// b
	val cambridge = NamedMethod("Cambridge", 10, "x30x14x1250x36x1470x58x16x70x18x90", "12")						// b
	val yorkshire = NamedMethod("Yorkshire", 10, "x30x14x50x16x1270x38x14x50x16x90", "12")							// b

	//val methods = List(superlative, yorkshire, triton, bristol)
	//val methods = List(superlative, cambridge, bristol, triton)
	//val methods = List(cambridge, bristol, triton, superlative)

	//val methods = List(cambridge, triton, bristol)
	//val methods = List(superlative, cambridge, bristol, triton)
	//val methods = List(bristol, triton, yorkshire)
	//val methods = List(yorkshire, bristol, london3)
	val methods = List(bristol, cambridge, yorkshire)

	val calling1 = "MH W W MH M MH H MW MH WH MW W M MWH" // Pooley
	val calling2 = "WWWH W MWWHH WHHH MW MWH W MMMWWHH WHH" // Kippin
	val calling3 = "MH W W MH S'W' S'W' M MH H MW MH WH MW W M MWH" // Pooley 2
	val calling4 = "H WHH MMH W MWHH W WH"	// Reading 1
	val calling5 = "H WHH MMH W MWHH WHHH WH" // Reading 2 / Robin
	val calling_b1 = "W MW MMWH W MMW MHH"
	val calling_b2 = "H WWH MMWWW MW MW M"
	val calling_b3 = "WW MH WWH MMW MHH"
	val calling_s4 = "H W MMH MMW MMW MWW MW M"
	val calling_t1 = "WHH MWHH W MMHH MMH W" // ***
	val calling_t2 = "MH MMW MWWW MWHHH MW M"
	val calling_t3 = "MH MMH W MWW MWHHH MW M"
	val calling_t4 = "WH W MMWW MMHH MMH W" // ***
	val calling_t5 = "WH W MWHH MW MMHH MMH W"
	val calling_s1 = "MWWH WW MMMWH W MH MW"
	val calling_s2 = "WWHH MMH MMW MWHHH"
	val calling_s3 = "HH MH W MW MWH WWHH WH"

	val calling_y1 = "MH WWH M'W'H MMH MW'H'"
	val calling_y2 = "WHH WHx MH WMH W"

	val calling_x1 = "WH W MM WWMMHH MMH W"

	//val calling = calling4
	val calling = calling_b3

	// B3
	// T 5040 3-Spliced (Score=3004659, COM=96, LR=3, ATW=243, music=680/419/158/158/27/3, LWM=11)  BCBBBYB-CCBBBY-CBYY-CBCBCY- CCBYBB-CCYBY-CYYC- YCYY-B YBBCC-B-CBYB-YYCYY- CYBCY- B(44/388) C(40/117) Y(42/175)  (LTLM=5, LA=10, homes=5) ATW
	// T 5040 3-Spliced (Score=3004625, COM=84, LR=3, ATW=243, music=660/398/149/149/32/4, LWM=10)  BCBBBYB-CBBBYB-CYBY-YBCYBB- YCYYY-CCBCY-CBBCC- YYYC-CCBYC-Y-CBCC-YYCYY- CBBBCB- B(44/374) C(42/138) Y(40/148)  (LTLM=5, LA=9, homes=4) ATW
	// T 5040 3-Spliced (Score=3004725, COM=96, LR=3, ATW=243, music=698/420/163/49/33/3, LWM=11)  BCBBBYB-CCBYY-CYBY-CBCBCY- CYBBYB-CCCBY-CYCY- YCYY-B YBBCC-B-CBYB-YYCYY- BYBBCC- B(44/405) C(40/121) Y(42/172)  (LTLM=5, LA=10, homes=5) ATW
	// T 5040 3-Spliced (Score=3004565, COM=88, LR=4, ATW=243, music=708/428/166/49/32/3, LWM=11)  BCBBBYB-CCBYY-CBYY-CBCBCY- CCBYBB-CCCBY-CYYC- YYYY-B YBBCC-B-CBCB-YYCYY- BYBBCB- B(46/423) C(40/114) Y(40/171)  (LTLM=5, LA=10, homes=5) ATW
	// T 5040 3-Spliced (Score=3004565, COM=94, LR=3, ATW=243, music=705/426/165/49/32/3, LWM=11)  BCBBBYB-CYBYY-CBYY-CBYBCY- CCBYBB-CCCBY-CYCC- YCYY-B YBBCC-B-CBCB-YYCYY- BYBBCB- B(46/423) C(40/115) Y(40/167)  (LTLM=5, LA=10, homes=5) ATW
	// T 5040 3-Spliced (Score=3004731, COM=94, LR=3, ATW=243, music=701/426/163/48/31/3, LWM=11)  BCBBBYB-CYBYY-CBYY-CBYBCY- CCBYBB-CCCBY-CYCY- YCYY-B YBBCC-B-CBCB-YYCYY- BYBBCC- B(44/409) C(40/119) Y(42/173)  (LTLM=5, LA=10, homes=5) ATW


	override val seed = None //Some("T 5040 3-Spliced (Score=3004725, COM=96, LR=3, ATW=243, music=698/420/163/49/33/3, LWM=11)  BCBBBYB-CCBYY-CYBY-CBCBCY- CYBBYB-CCCBY-CYCY- YCYY-B YBBCC-B-CBYB-YYCYY- BYBBCC- B(44/405) C(40/121) Y(42/172)  (LTLM=5, LA=10, homes=5) ATW")

	val complibMusic = new CompositeMusic(new MusicRun(4), new MusicRun(5), new MusicRun(6), new MusicRun(7), new MusicRun(8), new MusicRun(9), new Music56Rollup(), new Music65Rollup())
	override lazy val musicDefs = Array(complibMusic, new MusicRun(4), new MusicRun(5), new MusicRun(6), new Music56Rollup(), new Music65Rollup())

	def scoreFn(comp: Composition) = score(comp)

	def score(comp: Composition) =
		comp.methodsUsed.size*1000000 -
				comp.falseScore*100 +
				comp.atwScore*10 +
				ScoreFactory.balanceScore(comp)*4 +
				ScoreFactory.strictLenScore(comp)*4 -
				comp.longestNoComRun*6 +
				(if (comp.isAtw) 50 else 0) +
				2*comp.music(0) -
				4*(comp.longestAbsence)-8*comp.leadsToLastMethod -
				1*comp.leadsWithoutMusic

	def generate() = reanneal(this)

	override lazy val calls = List(Royal.Bob, Royal.Single, Royal.BigBob)

}