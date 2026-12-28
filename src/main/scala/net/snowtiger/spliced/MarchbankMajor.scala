package net.snowtiger.spliced

import net.snowtiger.ringing.{CompositeMusic, NamedMethod}
import net.snowtiger.spliced.composition.{Composition, Major}
import net.snowtiger.spliced.generator.SplicedGenerator
import net.snowtiger.spliced.score._
import net.snowtiger.spliced.search.SearchDefinitionBase

/**
 * @author mark
 */

object MarchbankMajor extends SplicedGenerator with SearchDefinitionBase with StandardMethods
{
	val lancashire = NamedMethod("A Lancashire", 8, "58-58.14-58-36-14-58.14-14.78", "12")// a, cps
	val bolonium = NamedMethod("O Bolonium", 8, "-38-14-12.58.16-34-58-16-58", "18")					// j
	val jovium = NamedMethod("Jovium", 8, "-38-14-12.58.16-34-58-16-58", "12")							// d
	val adelaide = NamedMethod("Adelaide", 8, "-58-14-56-36-14-58.36-36.18", "12")				// c, BE
	val deva = NamedMethod("Deva", 8, "-58-14.58-58.36-14-58-36-18", "18")								// j, G
	val jamesCollege = NamedMethod("James College", 8, "-58-14.58-12.36.12-14.38.12-16.78", "12")	// f, B
	val queenCamel = NamedMethod("Queen Camel", 8, "-58-14.58-56.38-14-58-14-18", "18")			// g, cps
	val venusium = NamedMethod("Venusium", 8, "-56-14.56-58.36-14-58-36-18", "18")				// j, G
	override val cornwall = NamedMethod("Cornwall", 8, "-56-14-56-38-14-58-14-58", "18")						// l, cps
	override val lessness = NamedMethod("Lessness", 8, "-38-14-56-16-12-58-14-58", "12") 				// f, B
	val ytterbium = NamedMethod("Ytterbium", 8, "-38-14-1256-16-12-58.16-12.78", "12")	// d, B
	val mareham = NamedMethod("Mareham", 8, "-58-14.58-12.38-12-18.36.12-18", "18")					// k
	val kilkenny = NamedMethod("Kilkenny", 8, "-58-14.58-12.38-12-18-12-78", "18")					// j
	val dereham = NamedMethod("Dereham", 8, "-38-14-12-16-34-1458-16-58", "12")							// b
	val conistonBluebird = NamedMethod("Z Coniston Bluebird", 8, "-3-4-2-1-2-5.4-6.7", "12" )	// b
	val cooktownOrchid = NamedMethod("K Cooktown Orchid", 8, "-38-14-1256-18-12-58-16-78", "12")	// a
	val turramurra = NamedMethod("Turramurra", 8, "-38-14-1258-16-14-38-56-78", "12")			// b

	val calling1 = "BWH WW B B B MHH BHH B B" // Alpha
	val calling1b = "BW H WW B B B MHH BH WWWH B B"
	val calling1c = "BWH V'V' WW B B B MHH BHH B B"
	val calling1d = "BWH V'V' WW B BHHH B MHH BHH B B"
	val calling1e = "BWH WW B BHHH B MHH BHH B B"
	val calling2 = "B H H W B B B B H H W B M W W"	// Beta
	val calling3 = "M M H B B B B M H H B B M H W" // Gamma
	val calling4 = "M M H WW B B B M H H B B M W W" // Gamma bis
	val calling5 = "B W W B M B H W B B B B H B W" //Delta
	val calling6 = "BMH MMH MWHH BHH WBBH MMH"
	val calling3b = "MMH V'V' BBBBMHH BBMH W"
	val emmaSouth = "MMWH' M'M'H' WH'H' W MH"
	val dfm = "BHH MW MMW MHH MWH B"
	val jad = "BBWH WH M'W'HH BB'FW'"
	val dillistone = "BMH BWH BH BH WHH BW BBB"
	val dfm2parts = Array("BWH MMWWH MBHH BH BHH BHH MWWH BWWHH", "B MMHH MBHH WB MB MMB MMWBHH")
	val smc2part = "WHHH WWH WBH M BMH WB WMH WBBH"
	val holland2part = "WWH MWWHH MMH MMBH MMHH MMBWWHH MMWWHH"
	val bradshaw2part = "WWH BHH WH MMBBW BB MWWH MMH"
	//val calling = dfm2parts(1)
	val calling = calling1

	//val methods = List(dereham, cornwall, lessness, bristol)
	//val methods = List(adelaide, cornwall, lessness, bristol)
	val methods = List(dereham, cornwall, adelaide, bristol)
	//val methods = List(cornwall, lessness, bristol)

	//override lazy val seedProvider = new OriginalCompSeedMayBeFalse(this)

	//override val seed = Some("T 5120 4-Spliced (Score=33524, COM=98, LR=7, ATW=196, music=637/184/42/42/9/3/49/43/307, LWM=93)  WBWE-E- EWBWW- EAAEA- AEE-WEWBE-W- BWWE-B BBE-BW B- E-WEEW WE-WWWWW W-WA- BAE-A-EAA-WEEWW W-WA- AEE-A-AAAAA-AEEWBE- A(36/103) B(22/77) E(48/168) W(54/289)  (LTLM=11, LA=34, homes=13) ATW")

	def generate() = reanneal(this)
	//def generate(): Unit = onenudge(this)
	//def generate() = prettyPrint()
	//def generate() = assessMethods()
	//def generate() = compareCallings()
	//def generate() = new TargetedSearch(this).varyFromSeed()

	//override def acceptNode(node: Node, leads: List[Lead]) = node.methods.forall(_==bristol) || node.music(0)>0

	def scoreFn(comp: Composition) = atwScore(comp)

	def atwScore(comp: Composition) =
		comp.methodsUsed.size*1/*000000*/ +
				(if (comp.isAtw) 1000 else 0) +
				comp.atwScore*160 -
				(if (comp.falseScore>0) 1000 else 0) -
				comp.falseScore*380 +
				ScoreFactory.balanceScore(comp)*1 +
				(ScoreFactory.strictLenScore(comp)*5) -
				comp.longestNoComRun*0 +
				1*(comp.music(0)+comp.music(1)+4*comp.music(2))
				//2000/(comp.falseScore+1) - 10*comp.falseScore

	val atwTarget = methods.size*Math.pow(methods(0).nbells-1, 2).toInt

	def atwScore2(comp: Composition) =
		comp.methodsUsed.size*1/*000000*/ +
				1000.0/(4+atwTarget-comp.atwScore) +
				600.0/(4+comp.falseScore) +
				(ScoreFactory.strictLenScore(comp)*5) -
				comp.longestNoComRun*0 +
				0*(comp.music(0)+comp.music(1)+4*comp.music(2))

	def atwScore3(comp: Composition) =
		comp.methodsUsed.size*1/*000000*/ +
				1000.0/(1+comp.falseScore+atwTarget-comp.atwScore) +
				(ScoreFactory.strictLenScore(comp)*5) -
				comp.longestNoComRun*0 +
				0*(comp.music(0)+comp.music(1)+4*comp.music(2))

	def balanceScore(comp: Composition) =
		comp.methodsUsed.size*1000000 +
				comp.atwScore*2 -
				comp.falseScore*200 +
				ScoreFactory.balanceScore(comp)*40 +
				(ScoreFactory.strictLenScore(comp)*4)/2 -
				comp.longestNoComRun*3 +
				(if (comp.isAtw) 100 else 0) +
				2*(comp.music(0)+comp.music(1))

	def musicScore(comp: Composition) =
		comp.methodsUsed.size*1000000 -
				comp.falseScore*200 +
				ScoreFactory.balanceScore(comp)*20 +
				ScoreFactory.strictLenScore(comp) -
				comp.longestNoComRun*3 +
				10*(comp.music(0)+comp.music(1))

	def noComScore(comp: Composition) =
		comp.methodsUsed.size*1000000 +
				comp.atwScore*20 +
				ScoreFactory.balanceScore(comp)*5 +
				(ScoreFactory.strictLenScore(comp)*3)/2 -
				comp.longestNoComRun*30 +
				(if (comp.isAtw) 100 else 0) +
				comp.music(0)+comp.music(1)

	val complibMusic = new CompositeMusic(new MusicRun(4), new MusicRun(5), new MusicRun(6), new MusicRun(7), new Music56Rollup(), new MusicCRU(), new MusicBack4Combinations())
	override lazy val musicDefs = Array(complibMusic, new MusicRun(4), new MusicRun(5), new MusicRun(5), new MusicRun(6), new MusicRun(7), new Music56Rollup(), new MusicCRU(), new MusicBack4Combinations())

	override lazy val calls = List(Major.Bob, Major.Single)


}