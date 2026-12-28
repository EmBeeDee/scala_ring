package net.snowtiger.spliced

import net.snowtiger.ringing.{CompositeMusic, NamedMethod}
import net.snowtiger.spliced.composition._
import net.snowtiger.spliced.generator.SplicedGenerator
import net.snowtiger.spliced.score._
import net.snowtiger.spliced.search.SearchDefinitionBase

/**
 *
 * @author mark
 */
object HallRoyal extends SplicedGenerator with SearchDefinitionBase
{
	val bristol = NamedMethod("Bristol", 10, "x50x14.50x50.36.14x70.58.16x16.70x16x10", "10")						// g
	val triton = NamedMethod("Triton", 10, "30x30.14x12x10x12x50.14x14.70.16x18.90", "12")							// f
	val catseye = NamedMethod("E Cat's Eye", 10, "-50-14.50-12.30-12-50.14-14.50.14-14.50", "10")				// l
	val superlative = NamedMethod("Superlative No.2", 10, "x38x1478x70x38x1470x38x14x3470x38x90", "12")	// b
	val cambridge = NamedMethod("Cambridge", 10, "x30x14x1250x36x1470x58x16x70x18x90", "12")						// b
	val yorkshire = NamedMethod("Yorkshire", 10, "x30x14x50x16x1270x38x14x50x16x90", "12")							// b
	val littleport = NamedMethod("LittlePort", 10, "x50x14.50x50.36.14x14.50x14x18", "10")							// m

	//val methods = List(triton, catseye, bristol, yorkshire)
	val methods = List(triton, catseye, bristol, yorkshire, cambridge)

	val calling1 = "MH WW MMHH MMH W MH WW MMHH MMH W"

	val calling = calling1

	//override val seed: Option[String] = Some("T 5120 4-Spliced (Score=4011724, COM=86, LR=3, ATW=322, music=790/585/131/29/15/8, LWM=20)  E-YT- BEY-EEBEEBET-BBYBB-TETTTE T-YYTYYTYY- YBBYBB- BETTY-TY E-YE- ETTEEEB-EEEBETE B(28/171) E(42/386) T(30/158) Y(28/75)  (LTLM=3, LA=17, homes=7)")

	def generate() = reanneal(this)
	//def generate() = prettyPrint()

	val complibMusic = new CompositeMusic(new MusicRun(4), new MusicRun(5), new MusicRun(6), new MusicRun(7), new MusicRun(8), new MusicRun(9), new Music56Rollup(), new Music65Rollup())
	override lazy val musicDefs = Array(complibMusic, new MusicRun(4), new MusicRun(5), new MusicRun(6), new Music56Rollup(), new Music65Rollup())

	def scoreFn(comp: Composition) = score(comp)

	def score(comp: Composition) =
		comp.methodsUsed.size*1000000 -
				comp.falseScore*100 +
				comp.atwScore*30 +
				ScoreFactory.balanceScore(comp)*4 +
				ScoreFactory.strictLenScore(comp)*4 -
				comp.longestNoComRun*40 +
				(if (comp.isAtw) 50 else 0) +
				2*comp.music(0) -
				4*(comp.longestAbsence)-8*comp.leadsToLastMethod -
				1*comp.leadsWithoutMusic

}