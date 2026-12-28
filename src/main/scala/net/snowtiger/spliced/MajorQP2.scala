package net.snowtiger.spliced

import net.snowtiger.spliced.composition.{Composition, Major}
import net.snowtiger.spliced.generator.SplicedGenerator
import net.snowtiger.spliced.score._
import net.snowtiger.spliced.search.SearchDefinitionBase

/**
 * @author mark
 */

object MajorQP2 extends SplicedGenerator with SearchDefinitionBase with NiceMethods
{
	//val calling = "WH BMH WM WHH W"
	//val calling = "H WHH WW B B BMWH"
	//val calling = "H WHH WWBHH"
	val calling = "MBH WW BHHH"
	
	//val calling = "B B B B W B B M H B W"
	//val calling = "B B B B W B H B H B W"
	//val calling = "B B W H B W"
	//val calling = "B M M H B W"

	//val calling = "H WHH WWB"
	//val calling = "HH MMW BBB"
	//val calling = "WH BM'H' W M W' /"

	//val calling = "H WHH WW B MH WM WH"

	//val calling = "WH B M'H'H BMH BH WWW' /"

	//val calling = "HH'H M'W WHH M'H'H' M'W MH' W'WH MMMW'HH'H"

	//val calling = "HH'H M'WWHH WMH' W'WH W'HH'H"

	//val calling = "HH'H M'WWHH WMH' W'WH W'H'"


	//val methods = List(lessness, cornwall, superlative, bristol)
	val methods = List(cornwall, yorkshire, cambridge, lessness, london, superlative, bristol)
	//val methods = List(lessness, cornwall, venusium, superlative, bristol)

	//override lazy val seedProvider = new OriginalCompSeedMayBeFalse(this)

	override val seed: Option[String] = Some("T 1280 7-Spliced (Score=7003389, COM=36, LR=2, ATW=168, music=361/109/36/21/19/0, LWM=2)  O-|Y @S-S@- Y|-B-O|L-YLOLO- B- B- @(4/32) B(6/98) L(6/42) O(8/143) S(4/5) Y(6/27) |(6/14)  (LTLM=12, LA=15, homes=5)")

	/*
	for (m <- methods)
	{
		println(m.toString+":")
		AnalyseMethods.printBestCourses(m)
		println
	}
	*/

	def generate() = onenudge(this)
	//def generate() = prettyPrint()

	def scoreFn(comp: Composition) = ScoreFactory(comp).qpFinder

	override lazy val musicDefs =
	{
		Array(new MusicCompLib(), new StandardMajorMusic(), new Music56Rollup(), new MusicLB(5), new Music65Rollup(), new MusicQueens())
	}

	override lazy val calls = List(Major.Bob, Major.Single)

}