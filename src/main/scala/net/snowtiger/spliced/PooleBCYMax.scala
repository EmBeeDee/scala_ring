package net.snowtiger.spliced

import net.snowtiger.ringing.NamedMethod
import net.snowtiger.spliced.composition.Composition
import net.snowtiger.spliced.generator.SplicedGenerator
import net.snowtiger.spliced.score.ScoreFactory
import net.snowtiger.spliced.search.SearchDefinitionBase
import net.snowtiger.spliced.tables.{Lead, Node}

/**
 * @author mark
 */

object PooleBCYMax extends SplicedGenerator with SearchDefinitionBase
{
	val bristol = NamedMethod("Bristol", 12, "x5Tx14.5Tx5T.36.14x7T.58.16x9T.70.18x18.9Tx18x1T", "1T")				// j
	val yorkshire = NamedMethod("Yorkshire", 12, "x3Tx14x5Tx16x127Tx38x149Tx50x16x7Tx18xET", "12")						// b
	val cambridge = NamedMethod("Cambridge", 12, "x3x4x25x36x47x58x69x70x8x9x0xE", "12")											// b

	val calling1 = "WWH H W MWW H"
	val calling2 = "WH H MWWH W MWH"
	val calling3 = "W MW M MW MW WH"
	val calling4 = "H WMMM WH WWMH"

	val calling = calling3*2

	val methods = List(bristol, yorkshire)
	//val methods = List(bristol, cambridge, yorkshire)

	override val seed = Some("T 5040 2-Spliced (Score=2007079, COM=16, LR=23, ATW=242, music=295/13/105/7, LWM=38)  BBBBBBBBBBB-BYB-Y-YYYYY YYYYY-YYYYYY YYYYY-BBBB-BYB-Y-BBBBBBB-BBB- BBBBBBBBBBB-BYB-Y-YYYYY YYYYY-YYYYYY YYYYY-Y-BYB-Y-BBBBBBB-BBB- B(54/192) Y(51/103)  (LTLM=12, LA=24, homes=6) ATW")

	def scoreFn(comp: Composition) =
		comp.methodsUsed.size*1000000 -
				120*comp.falseScore +
				10*ScoreFactory.balanceScore(comp) +
				2*ScoreFactory.strictLenScore(comp) +
				4*(comp.atwScore) +
				(1*comp.music(0)+4*comp.music(1)+40*comp.music(2)) -
				1*(comp.longestAbsence)-1*comp.leadsToLastMethod -
				10*comp.leadsWithoutMusic

	def generate() = onenudge(this)
	//def generate() = prettyPrint()

	/** Leads in the node passed as a convenience, to avoid cost of regen */
	override def acceptNode(node: Node, leads: List[Lead]) =
		node.internalCom<4
}
