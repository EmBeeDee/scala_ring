package net.snowtiger.spliced

import net.snowtiger.ringing.NamedMethod
import net.snowtiger.spliced.composition.Composition
import net.snowtiger.spliced.generator.SplicedGenerator
import net.snowtiger.spliced.score.ScoreFactory
import net.snowtiger.spliced.search.SearchDefinitionBase

/**
 * @author mark
 */

object PooleJabberMax extends SplicedGenerator with SearchDefinitionBase
{
	val calooh = NamedMethod("Calooh!", 12, "-34-14.5T-7T.36-7T-1T-90.16.70-18-9T.18-10.ET", "1T")				// l
	val manxome = NamedMethod("Manxome", 12, "-5T-14.5T-12.36.7T.34-1T-16-70.16-18.9T-90-1T", "1T")				// m
	val snicker = NamedMethod("Snicker-Snack!", 12, "34-5T.14-5T-36.14.78.9T.10-9T-70-78-1T-10-1T", "1T")	// j2
	val frabjous = NamedMethod("Frabjous", 12, "34-5T.14-5T-1T-14-125T-14-70.16-18.9T-90-1T", "1T")				// k2

	val calling1 = "WH WWH MWHH MW MH MWWHHH MH MMWHH"
	val calling2 = "H WHH MWWHH MHH WMHHH WH"
	val calling = calling2

	val methods = List(calooh, manxome, snicker, frabjous)

	override val seed = None // Some("T 5088 4-Spliced (Score=4007098, COM=68, LR=5, ATW=484, music=378/28/87/7, LWM=25)  ASSSSSABB'R' RBBBRBB-R- ASAARRA-A ASAB-BBRBB-RB'A BBRBRSS' ARRSABASS-BR BBRBB- AAASRS'R' SAARRAA-SSRBBBR-RARAARS'R' AA-BR-SSASR-SSAAAS A- A(30/191) B(26/86) R(26/42) S(24/59)  (LTLM=9, LA=18, homes=11, balance=80%) ATW")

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
