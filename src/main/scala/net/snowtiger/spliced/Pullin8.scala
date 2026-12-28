package net.snowtiger.spliced

import net.snowtiger.ringing.{NamedMethod, Row, UnnamedMusic}
import net.snowtiger.spliced.composition.Composition
import net.snowtiger.spliced.generator.SplicedGenerator
import net.snowtiger.spliced.score._
import net.snowtiger.spliced.search.SearchDefinitionBase
import net.snowtiger.spliced.tables.{Lead, Node}

/**
 * For Alan Reading. Also re-purposed to do the PPE Core 7, and my Renaissance 7.
 * @author mark
 */
object Pullin8 extends SplicedGenerator with SearchDefinitionBase with NiceMethods
{
	val ealing = NamedMethod("Ealing", 8, "-58-14-56-36-14-58-14-58", "12")						// f
	val syston = NamedMethod("O Syston", 8, "38-58.14-58-18-14-58.14-14.58", "12")		// a
	val kentd = NamedMethod("Kent", 8, "34-34.18-12-18-14-38-16-58", "18")						// m
	val equinox = NamedMethod("Q Equinox", 8, "-38-14-12-38.14-34.18-56-78", "18")	// g
	val speedballP = NamedMethod("P Speedball", 8, "x38x14x12x36.14x12.58x56x18", "12")	// e, BDK

	val calling = "MH W BMH BH M'H'H' M'H BH' W' IHHH BMMMWHHH VMWHHH BMH MMIBFHHH"

	val methods = List(equinox, deva, yorkshire, ealing, speedballP, superlative, syston, kentd)

	//override val seed: Option[String] = Some("nottingham8/nottingham8_r3.txt")
	//override lazy val seedProvider = new OriginalCompSeedMayBeFalse(this)

	//override val seed: Option[String] = Some("T 5024 8-Spliced (Score=8014166, COM=133, LR=3, ATW=392, music=201/46/59/16/20/10/1/0/1/0, LWM=86)  DKD-SOYESY- YQQYQ-K YDKK-KSOQK-PEPE- KSQDKK-SQ- SEP'SYYQ' OYOYES' YYS'O- YS-KYQQ' QSDQ'SY-OY- OOQSS- OQQD- OYES-ED-EPOD E-YE PES-O PED-E- DEP- OOOSS- POPP-YQ-KY QQYD-DQY- DD- K- D-KKK E-YSEP- E-DEDQ-E-OPPOP D-POP POPE-DE- DD- PS- D(21/31) E(21/29) K(15/23) O(20/19) P(19/31) Q(19/16) S(20/33) Y(22/19)  (LTLM=24, LA=56, homes=28) ATW")

	// T 5024 8-Spliced (Score=8014144, COM=122, LR=4, ATW=392, music=211/45/55/16/13/18/1/0/1/1, LWM=83)  SD-DQSQ- YYQQQ-YQK-PQD-EPEEE- QDYDY-KKDQY- E'SSYS' SSESOO' YYS'O- PDPP-POP' YYEDS'SQ-OS- QPO- QE- EYOOO-EYS-PPP PO-O PEQ-EY O-SYOO- OPPED- OODS- Q-KK E-KKKEE-QDY- YEYOOS- PS- D-SED KK-YOSED- E-SE SYS-YYS-OY ESOQ-PE POPE-Y- K- PQ- D(14/8) E(24/26) K(11/13) O(23/27) P(20/36) Q(17/26) S(24/40) Y(24/35)  (LTLM=41, LA=74, homes=28) ATW
	// T 5056 8-Spliced (Score=8014166, COM=135, LR=3, ATW=392, music=201/46/59/16/20/10/1/0/1/0, LWM=86)  DKD-SOYESY- SQQSQ-K YDKK-KSOQK-PEPE- KSSEDKK-YQ- SEP'SYYQ' OYOYEY' YYS'O- YS-KYOQ' QSDQ'SY-OS- OOQSS- OQQD- OYES-ED-EPOD E-YE PEY-O PED-E- DEP- OOOSQ- POPP-YS-KY QQYD-DQY- DD- K- D-KKK E-YSEP- E-DEDQ-E-OPPOP D-POP POPE-DE- DD- PS- D(21/31) E(22/30) K(15/23) O(21/19) P(19/31) Q(17/15) S(21/34) Y(22/18)  (LTLM=24, LA=56, homes=28) ATW
	// T 5024 8-Spliced (Score=8014166, COM=133, LR=3, ATW=392, music=201/46/59/16/20/10/1/0/1/0, LWM=86)  DKD-SOYESY- YQQYQ-K YDKK-KSOQK-PEPE- KSQDKK-SQ- SEP'SYYQ' OYOYES' YYS'O- YS-KYQQ' QSDQ'SY-OY- OOQSS- OQQD- OYES-ED-EPOD E-YE PES-O PED-E- DEP- OOOSS- POPP-YQ-KY QQYD-DQY- DD- K- D-KKK E-YSEP- E-DEDQ-E-OPPOP D-POP POPE-DE- DD- PS- D(21/31) E(21/29) K(15/23) O(20/19) P(19/31) Q(19/16) S(20/33) Y(22/19)  (LTLM=24, LA=56, homes=28) ATW
	// T 5056 8-Spliced (Score=8014170, COM=133, LR=3, ATW=392, music=202/46/59/16/20/10/1/0/1/0, LWM=86)  DKD-SOYESY- YQQYQ-K YDKK-KSOQK-PEPE- KSSEDKK-SQ- SEP'SYYQ' OYOYES' YYS'O- YS-KYQQ' QSDQ'SY-OY- OOQSS- OQQD- OYES-ED-EPOD E-YE PES-O PED-E- DEP- OOOSS- POPP-YQ-KY QQYD-DQY- DD- K- D-KKK E-YSEP- E-DEDQ-E-OPPOP D-POP POPE-DE- DD- PS- D(21/31) E(22/30) K(15/23) O(20/19) P(19/31) Q(18/15) S(21/34) Y(22/19)  (LTLM=24, LA=56, homes=28) ATW

	def generate() = reanneal(this)
	//def generate() = prettyPrint()

	//override def acceptNode(node: Node, leads: List[Lead]) = node.methods.forall(_==bristol) || node.music(0)>0

	def scoreFn(comp: Composition) = atwScore(comp)

	def atwScore(comp: Composition) =
		comp.methodsUsed.size*1000000 -
				comp.falseScore*300 +
				comp.atwScore*30 +
				ScoreFactory.balanceScore(comp)*5 +
				(ScoreFactory.strictLenScore(comp)*3)/2 -
				comp.longestNoComRun*20 +
				(if (comp.isAtw) 50 else 0) +
				4*(comp.music.sum)

	def balanceScore(comp: Composition) =
		comp.methodsUsed.size*1000000 -
				comp.falseScore*300 +
				comp.atwScore*20 +
				ScoreFactory.balanceScore(comp)*40 +
				(ScoreFactory.strictLenScore(comp)*3)/2 -
				comp.longestNoComRun*3 +
				(if (comp.isAtw) 100 else 0) +
				comp.music(0)+comp.music(1)

	def noComScore(comp: Composition) =
		comp.methodsUsed.size*1000000 +
				comp.atwScore*25 +
				ScoreFactory.balanceScore(comp)*5 +
				(ScoreFactory.strictLenScore(comp)*3)/2 -
				comp.longestNoComRun*30 +
				(if (comp.isAtw) 100 else 0) +
				comp.music(0)+comp.music(1)

	val backRounds = new UnnamedMusic(){
		override def countMusic(row: Row) = if (row.reverse.isRounds) 1 else 0
	}

	val music7568 = new UnnamedMusic() {
		override def countMusic(row: Row): Int =
		{
			if (row.bellAt(5)==7 && row.bellAt(6)==5 && row.bellAt(7)==6 && row.bellAt(8)==8)
				1
			else
				0
		}
	}

	val music7468 = new UnnamedMusic() {
		override def countMusic(row: Row): Int =
		{
			if (row.bellAt(5)==7 && row.bellAt(6)==4 && row.bellAt(7)==6 && row.bellAt(8)==8)
				1
			else
				0
		}
	}

	override lazy val musicDefs =
		Array(new MusicRun(4), new MusicRun(5), new Music56Rollup(), new Music65Rollup(),
			music7568, music7468, new MusicQueensRow(), new MusicWhittingtonsRow(), new MusicTittumsRow(), backRounds)

	/** Leads in the node passed as a convenience, to avoid cost of regen */
	override def acceptNode(node: Node, leads: List[Lead]) =
	{
		/*
		if (node.startLH == Row("16532478"))
		{
			val inSeed = node.methodsUsed == Set(getCallingMethod)
			inSeed || node.methods.size<=2
		}
		else if (node.startLH == Row("15324786") || node.startLH == Row("17234586"))
		{
			val inSeed = node.methodsUsed == Set(getCallingMethod)
			inSeed
		}
		else if (node.startLH == Row("14238765"))
		{
			val inSeed = node.methodsUsed == Set(getCallingMethod)
			val i = leads.map(_.startLH).indexOf(Row("15763842"))
			inSeed || (i>=0 && lessnessOrCornwall.contains(node.methods(i)))
		}
		else*/
			super.acceptNode(node, leads)
	}
}