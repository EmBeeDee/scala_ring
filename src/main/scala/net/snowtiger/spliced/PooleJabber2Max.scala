package net.snowtiger.spliced

import net.snowtiger.ringing.NamedMethod
import net.snowtiger.spliced.composition.Composition
import net.snowtiger.spliced.generator.SplicedGenerator
import net.snowtiger.spliced.score.ScoreFactory
import net.snowtiger.spliced.search.SearchDefinitionBase
import net.snowtiger.spliced.tables.Splice

/**
 * @author mark
 */

object PooleJabber2Max extends SplicedGenerator with SearchDefinitionBase
{
	val calooh = NamedMethod("Calooh!", 12, "-34-14.5T-7T.36-7T-1T-90.16.70-18-9T.18-10.ET", "1T")				// l
	val manxome = NamedMethod("Manxome", 12, "-5T-14.5T-12.36.7T.34-1T-16-70.16-18.9T-90-1T", "1T")				// m
	val snicker = NamedMethod("Snicker-Snack!", 12, "34-5T.14-5T-36.14.78.9T.10-9T-70-78-1T-10-1T", "1T")	// j2
	val frabjous = NamedMethod("Frabjous", 12, "34-5T.14-5T-1T-14-125T-14-70.16-18.9T-90-1T", "1T")				// k2
	val jubjub = NamedMethod("Jubjub", 12, "34-34.1T-56.7T.36-347T-1T-90.16.70-16.78.1T-90-ET", "1T")	// j2

	val calling3 = "WW MH W MWWHH WH"
	val calling = calling3*2

	val methods = List(calooh, manxome, snicker, jubjub)

	//override val seed = Some("T 5040 4-Spliced (Score=4010427, COM=56, LR=4, ATW=484, music=428/21/136/8, LWM=32)  CCCCJJC-M-JCJ-JCC JJ- SSSSMJJJM-JJ C-MSMMSS-JJ-SMJ- JJ- SSSMJJJMS-C- SMMJMMS-JJ-CCCJ JMJ-JJJCC- SSSMSSSSM-M MSS-SMJMMS-SS-C- M- CCCCJJC-M SS- C(21/75) J(32/83) M(23/55) S(29/215)  (LTLM=16, LA=23, homes=13, balance=65%) ATW")

	def scoreFn(comp: Composition) = musicFinder2(comp) //ScoreFactory.atwFinder(comp)

	def musicFinder2(comp: Composition) =
		comp.methodsUsed.size*1000000 +
				comp.com*2 +
				ScoreFactory.balanceScore(comp)*2 +
				ScoreFactory.strictLenScore(comp)*2 +
				2*(comp.atwScore) + (if (comp.isAtw) 40 else 0) +
				(4*comp.music(0)+2*comp.music(1)+4*comp.music(2))*5040/comp.length -
				comp.longestNoComRun*20 -
				1*(comp.longestAbsence)-1*comp.leadsToLastMethod -
				1*comp.leadsWithoutMusic -
				comp.falseScore*45

	def generate() = reanneal(this)
	//def generate() = greedy(this)
	//def generate() = prettyPrint()

	//override def acceptSplice(splice: Splice): Boolean = splice.methodsUsed.size<2 // splice.com<3
	override def acceptSplice(splice: Splice): Boolean = splice.com<2
}
