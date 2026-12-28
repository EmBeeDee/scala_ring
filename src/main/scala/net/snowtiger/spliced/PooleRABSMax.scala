package net.snowtiger.spliced

import net.snowtiger.ringing.NamedMethod
import net.snowtiger.spliced.composition.Composition
import net.snowtiger.spliced.generator.SplicedGenerator
import net.snowtiger.spliced.score.ScoreFactory
import net.snowtiger.spliced.search.SearchDefinitionBase

/**
 * @author mark
 */

object PooleRABSMax extends SplicedGenerator with SearchDefinitionBase
{
	val bristol = NamedMethod("Bristol", 12, "x5Tx14.5Tx5T.36.14x7T.58.16x9T.70.18x18.9Tx18x1T", "1T")				// j
	val avon = NamedMethod("Avon", 12, "x5x4.5x5.30.4x70.1.36x9.30.8x8.9x8x1", "1T")
	val strathclyde = NamedMethod("Strathclyde", 12, "36x56.14.5Tx5T.36x14x3T.16x16.3T.16x16.3T.16x16.3T", "1T")	// k
	val rigel = NamedMethod("Rigel", 12, "36x7T.18x9T.50.36.14x1470.5T.14.36.9T.10.58x16.7T.16.70.16.ET", "1T")	// l

	val calling = "W'H' WH W MMW'H' MH W'H' WWW'H' MWWH"

	val methods = List(bristol, rigel, strathclyde, avon)

	override val seed = Some("T 5088 4-Spliced (Score=4007098, COM=68, LR=5, ATW=484, music=378/28/87/7, LWM=25)  ASSSSSABB'R' RBBBRBB-R- ASAARRA-A ASAB-BBRBB-RB'A BBRBRSS' ARRSABASS-BR BBRBB- AAASRS'R' SAARRAA-SSRBBBR-RARAARS'R' AA-BR-SSASR-SSAAAS A- A(30/191) B(26/86) R(26/42) S(24/59)  (LTLM=9, LA=18, homes=11, balance=80%) ATW")

	def scoreFn(comp: Composition) = musicFinder2(comp) //ScoreFactory.atwFinder(comp)

	def musicFinder2(comp: Composition) =
		comp.methodsUsed.size*1000000 +
				ScoreFactory.balanceScore(comp)*2 +
				ScoreFactory.strictLenScore(comp) +
				10*(comp.atwScore) +
				(4*comp.music(0)+2*comp.music(1)+4*comp.music(2)) -
				1*(comp.longestAbsence)-1*comp.leadsToLastMethod -
				1*comp.leadsWithoutMusic -
				comp.falseScore*25

	def generate() = reanneal(this)
	//def generate() = prettyPrint()

}
