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
object Salter2Royal extends SplicedGenerator with SearchDefinitionBase
{
	val remus = NamedMethod("Remus", 10, "-3-4-2.5.6-34-5-6-67-6-7", "10")																	// l

	var tricky1 = NamedMethod("D Tricky 1", 10, "30-50.14-50-30.12-70.18.36.14.36.10.58.12-10", "12")				// b
	var tricky3 = NamedMethod("D Tricky 3", 10, "34-30.16.58.12-18.70.14-50.36.12-10-18-70", "10")					// l
	var tricky4 = NamedMethod("D Tricky 4", 10, "30-50.14-50-30.12-70.18.36.14.36.10.58.12-90", "12")				// a
	var tricky6 = NamedMethod("D Tricky 6", 10, "-50.38.16.70.12.50.18.70-14.30-12-10-18-70", "10")					// j1
	var tricky8 = NamedMethod("S Tricky 8", 10, "34-50.14-50-36.14-70.18-16-70-12.38.10", "10")							// g
	var tricky9 = NamedMethod("S Tricky 9", 10, "30-50.14-50-36.12-70.58.16-16.70-36.18.30", "12")					// c1
	var tricky10 = NamedMethod("D Tricky 10", 10, "34-30.14-12.70.36.14.70.14.58.36.12-10.58-58.10", "10")	// m

	var tricky5a = NamedMethod("X Tricky 5a", 10, "30-50.14-50-10-14.70.38.16-36.10.38.16-90", "12")				// a
	var tricky5b = NamedMethod("X Tricky 5b", 10, "30-50.14-50-10-14.70.18.36.12-50.18.36.12.90", "12")			// a
	var tricky5c = NamedMethod("X Tricky 5c", 10, "30-50.14-50-10-14.70.18.36-36.10.58-12.90", "12")				// a
	var tricky5d = NamedMethod("X Tricky 5d", 10, "30-50.14-50-10-14.70.38.16-16.30-12.38.10", "12")				// b

	//val methods = List(tricky8, tricky5d, remus)
	val methods = List(tricky8, tricky6, remus)

	val calling_agr = "H V'I'X X X'H'M' X'H X'H'HM S'F'M MM'W'H' M'W SS'M'"
	val calling_bond_2part = "BV FBWW MH BV FBW MWWHH WH"
	val calling_pip = "WH WWHH WHH MWWHH MWWHH WH WWHH MMH MW MWWHH"

	val calling = calling_bond_2part

	override val seed: Option[String] = Some("T 5120 3-Spliced (Score=3009483, COM=90, LR=4, ATW=243, music=812/539/186/40/19/10, LWM=13)  D-R-RRS RRR-R-DS-DD-SSSDRS-DRR- SDRS-R-DDS-R-RDSSS-RS R-RDDD-SDRDS-SDRD- RS- DSSSDR-DRDS- D(42/250) R(44/309) S(42/253)  (LTLM=4, LA=9, homes=6) ATW")

	def generate() = greedy(this)
	//def generate() = prettyPrint()

	val complibMusic = new CompositeMusic(new MusicRun(4), new MusicRun(5), new MusicRun(6), new MusicRun(7), new MusicRun(8), new MusicRun(9), new Music56Rollup(), new Music65Rollup())
	override lazy val musicDefs = Array(complibMusic, new MusicRun(4), new MusicRun(5), new MusicRun(6), new Music56Rollup(), new Music65Rollup())

	def scoreFn(comp: Composition) = score(comp)

	def score(comp: Composition) =
		comp.methodsUsed.size*1000000 -
				comp.falseScore*110 +
				comp.atwScore*30 +
				ScoreFactory.balanceScore(comp)*4 +
				ScoreFactory.strictLenScore(comp)*4 -
				comp.longestNoComRun*40 +
				(if (comp.isAtw) 50 else 0) +
				2*comp.music(0) -
				4*(comp.longestAbsence)-8*comp.leadsToLastMethod -
				1*comp.leadsWithoutMusic

}