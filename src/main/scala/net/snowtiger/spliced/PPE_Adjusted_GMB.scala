package net.snowtiger.spliced

import net.snowtiger.ringing.NamedMethod
import net.snowtiger.spliced.composition.{Composition, Major}
import net.snowtiger.spliced.generator.SplicedGenerator
import net.snowtiger.spliced.score._
import net.snowtiger.spliced.search.SearchDefinitionBase

/**
 * @author mark
 */

object PPE_Adjusted_GMB extends SplicedGenerator with SearchDefinitionBase with StandardMethods
{
	val lancashire = NamedMethod("A Lancashire", 8, "58-58.14-58-36-14-58.14-14.78", "12")// a, cps
	val bolonium = NamedMethod("O Bolonium", 8, "-38-14-12.58.16-34-58-16-58", "18")					// j
	val jovium = NamedMethod("Jovium", 8, "-38-14-12.58.16-34-58-16-58", "12")							// d
	val adelaide = NamedMethod("Adelaide", 8, "-58-14-56-36-14-58.36-36.18", "12")				// c, BE
	val deva = NamedMethod("Deva", 8, "-58-14.58-58.36-14-58-36-18", "18")								// j, G
	val jamesCollege = NamedMethod("James College", 8, "-58-14.58-12.36.12-14.38.12-16.78", "12")	// f, B
	val queenCamel = NamedMethod("Queen Camel", 8, "-58-14.58-56.38-14-58-14-18", "18")			// g, cps
	val venusium = NamedMethod("Venusium", 8, "-56-14.56-58.36-14-58-36-18", "18")				// j, G
	override val cornwall = NamedMethod("W Cornwall", 8, "-56-14-56-38-14-58-14-58", "18")						// l, cps
	val ytterbium = NamedMethod("Ytterbium", 8, "-38-14-1256-16-12-58.16-12.78", "12")	// d, B
	val mareham = NamedMethod("Mareham", 8, "-58-14.58-12.38-12-18.36.12-18", "18")					// k
	val kilkenny = NamedMethod("Kilkenny", 8, "-58-14.58-12.38-12-18-12-78", "18")					// j
	val hainault = NamedMethod("Hainault", 8, "-38-14-58-16-12-58.14-16.58", "12")					// c

	val callings = Map(
		"agr" -> "MH IBF WWM FWWW IF IWWW BWHH WBHHH MH WVBFI FFWH VVVWH IWMH WMM WHH WMH WHHH",
		"agr1" -> "MH WW BMWH BMM BBBW BHH MHH MW' MWHH WH' MWW BWW BHH WMH WHHH",
		"agr2" -> "MH WW BMWH BMM BBBW BHH MHH MW MWHH WH MWW BWW BHH WMH WHHH",
		"agr3" -> "MH WW BMWH BM WWW MBBB WBHH MHH MW MWHH WB WWH WWWB WWBHH WMH WHHH",
		"mbd0" -> "H W BH MBBBBBH B MH BH W B MMH MW MW MMBWW MW MWW MH",
		"mbd1" -> "H W BH MB MMH BH W BH'H MM'WH BBBWH BW BBBH BHH MBBWW MH",
		"mbd2" -> "BBB MWH' W'W BBH BH BB MMBBBBBHH' W'W MH BH WWB",
		"mbd3" -> "H W BMH W MWWH BBMH W BW BH BBBBBWH BW BBWW BH",
		"mbd4" -> "BH MW BBBB MW MW MW BB M'W' MH W BBH WH BBB",
		"new3" -> "B B M H M B B W W H W B H M M H H M H H W H M W B M M H H M M B H M H B H M M B M B",
		"new4" -> "B M M H H M M B H M H B H M H B W W H W B M H M B M M H H M M B H M H B H M M B M B",
		"new5" -> "B H B H M H B H M H B W W H W B M H H M H H M H B M M H H M M B H M H B H M M B M B",
		"new6" -> "B H B H M H W H H M H B W H H W H M H B W W H W B B M H H M M B H M H B H M M B M B",
		"new7" -> "M H M B M M H H M M H M M B H M H B H M H B W W H W B B M M H B H M H B H M M B M B"
	)

	val callings44 = List(
		"B B B H M W B W H M H H M M B H M B B M B H W H B B W B M H H M M B H M H B H M M B M B",	// 0
		"B B B H M W B W H H B W B H W H M M W M H H W H M B M M B H B B H W B B W W H W W H M B",	// 1
		"B B B H M W B W H H B W B H W H M M W M H H W H M W B H H M M B H M B B W W H W W H M B",	// 2 T 5056 8-Spliced (Score=8031545, COM=133, LR=3, ATW=392, music=575/139/53/14, LWM=49)  BLYC-BMBBB-Y Y-M WMCML- MS-BWBW-WWLM Y-BYC-AW B- SASAA- MCM-Y LWY-AW BM-BBB WC- CW-YLLLM- SASA-WBBW W-YAY-WLA-MWYS- CASC- SSLM-MS- AM-YLL-L WMS-CACAM- SAY- MC-WWBL L-YY CC-ACCW- SSC-BS MB-A-AAS A-CY LS-B WS- CMWBM-B-AW B- SCS-CSA-M A(21/72) B(22/152) C(20/57) L(15/35) M(21/53) S(21/77) W(22/88) Y(16/41)  (LTLM=31, LA=44, homes=30) ATW
		"B B B H M W B H B B M M B H M B B W W H W W M H W H H M B H M H H B W B H W H M M B M B",	// 3
		"B B B H M W B H M M B H H M B H W H M H W W B B H W H M M B B B H M B B W W B H H B H B",	// 4
		"B M H B W B M H W H M H W W H W B M B H M M B H H M M B H M H B H M H B M W H M M B M B",	// 5
		"B M H B W H M B H M H B H M H B W W H W W M H W H H M M B B H H M M B M H W H M M B M B",	// 6
		"B H B B M M B B H H B W B W H H B W H B H W H B B W W H M W W M H B H H M W H B W W H W",	// 7
		"B H B B M M B B H H W H B H M W B W H H B W H B H W H B B W W H W M M W H B W W M W W B",	// 8
		"B H B B M M B H H W M M W H B W W M W M H B H M W B W H M H H M B H W H B B W B M B H B",	// 9
		"B H B H B M B B M B H H W B H M W B W H M H W B B W B B W B H B H W W M H B H M M B M B",	// 10
		"B H B H B M B B H H W H B H M H B W H H W M H B H W H B H B B W H H B W H B H H B B M B",	// 11
		"B H B H B M M B B M W B W W H W W B B H W H M B H H W H B H M W B W H H B W B H W H M W",	// 12
		"B H B H B M M H H W H M B H H W H B H M H B W W H W W B H B W H H B W B H W H M M B M B",	// 13
		"B H B H M H B H M W B W H M H H M B H W H M H H M W B W B B W B H B H W M H M M W M M H",	// 14
		"B H B H M H B H M W B H M B B M W B H B H H M B H W H M H W W H W B H H B W B H W H M W",	// 15 T 5056 8-Spliced (Score=8031810, COM=131, LR=4, ATW=392, music=622/154/51/17, LWM=47)  BBBWC-BCSLC- SMSYW-SC- MWY-WLM B- MSM-BW WLML- L-LC CL-CY WYC-ASLC- CSAA-LMBB Y-BC-CS W-LC SL-WWB-M B- WYS-BM- AW- MC-LMW Y-Y- BMM-MS- AWB-CCAAC- WBBWB-SAAS CW-B YAS- CMYM-AAM BM-LYCW- YLSS- CS-Y LWWL-AMYM Y-Y- CMWY-AAAAC- L-A WWBW-B A(18/67) B(21/168) C(23/89) L(17/22) M(21/43) S(17/76) W(24/102) Y(17/55)  (LTLM=43, LA=43, homes=32) ATW
																																																//		T 5056 8-Spliced (Score=8031815, COM=131, LR=4, ATW=392, music=623/154/51/17, LWM=47)  BBBWC-BCSLC- SMSYW-SC- MWY-WLM B- MSM-BW WLML- L-LC CL-CY WYC-ASLC- CSAA-LMBB Y-BC-CS W-LC SL-WWB-M B- WYS-BM- AW- MC-LMW Y-Y- BMM-MS- AWB-CCAAC- WBBWB-SAAS CW-B YAS- CMYM-AAM BM-LYCW- YLSS- CS-Y LWWL-AMYM Y-Y- CMWY-AAAAC- L-A WWBW-B A(18/67) B(21/168) C(23/89) L(17/22) M(21/43) S(17/76) W(24/103) Y(17/55)  (LTLM=43, LA=43, homes=32) ATW
		"B H B H M H B H M H B W W H W W M H W H H M M B B H H M H H B W H H B M H W H M M B M B",	// 16 T 5120 8-Spliced (Score=8031730, COM=135, LR=3, ATW=392, music=587/142/64/17, LWM=57)  WBMWM-BW B- CMCMBB-ASA- SSC-SL- BWB-CMSYL- CY-CL- MWYM-AAML-SY A-CLW B- WBBM-ASAAC-AASA-LLYCY- SW-AACAA- CYLC- MS-A SACA-WB-LW MSM-SMCYW- WC- L-BBLLW B- YLSS- CC-BBWC-MMW B- YAMM- WYMM-BBB L-A- MBWWC-YWM CM- L-WYL W-YY CC-CS W-WYSA-M A(21/110) B(21/93) C(23/50) L(16/44) M(23/95) S(17/57) W(23/101) Y(16/37)  (LTLM=28, LA=44, homes=30) ATW
		"B H B H M H B H M H B W H M M W H B B H H B W H B H W B M B B B H M M B H H W M H H M B",	// 17
		"B H B H M H B H M H B H B H H M H B H M H H W H M H W W H W B H H B W B H W H M M B M B",	// 18
		"B H B H M H B H M H B H M B H M H B H M H H B B W B H B H B B W H M H H M B H H B B M B",	// 19
		"B H B H M H W H H M B H W H M W M M B H H M H B W W H B B W H H B W B H W H M H W H M B",	// 20
		"B H B H M H W H H M B H W H M H W W H W W H M M B B M W M H M W B W H H B W B H W H M W",	// 21
		"B H B H M H W H H M B H W H M H H M W M H M W B W H H B W B H W B W H W W H M M B M M W",	// 22
		"B H B H W W B W H M M W H B B H H B W H B H W H B B W W H H B H H W H B H M W B H M M H",	// 23
		"B H M M B H W H B H M M H H M W B W H M H W B B W B B W B H B H W W H H W M M W M H W B",	// 24
		"B H M M B H W H B H M H W H H W M M B H H M H B W B B W B H B H B B W H M H W H M H W B",	// 25
		"B H M M B H W H M W B H M H H B W B H W H M M H H M W B H M W M H M B B W W H W W H M B",	// 26
		"B H M H H M H H B W H B H W H M H W W H W W H M M W M H M B M H M W B M H W H M M B M B",	// 27 T 5120 8-Spliced (Score=8031395, COM=130, LR=4, ATW=392, music=532/147/58/13, LWM=51)  BWB-BW YMYC- L-BC- MMCY- YS-BMW MMW- CCSCSSS- MLWMW-Y LS-SAAC- MCM-AAAA- BLYW-L- BWS-BC- YAML-SAAS A-MS- CMMM-CCS CL-AW WC- MWMSM-LA-LWLW-CSLC-CW- SSLSA-WYL Y-LY-BWWB B- L-A WBWBB-MS Y-SA-BMBB B- SSY-B WYM- L-CAACA-YCC Y-Y L-CSY SS-WB A(18/92) B(20/129) C(22/28) L(17/18) M(21/80) S(24/96) W(21/60) Y(17/29)  (LTLM=40, LA=54, homes=31) ATW
																																																//		T 5120 8-Spliced (Score=8031660, COM=133, LR=3, ATW=392, music=601/134/54/20, LWM=52)  BWB-BCSA- AASC-BMBW- SAY- W-BBWBL- SSLSS- WBWMM-Y MCS-B B- BYA-ASLC- CW-CM B- YAYY-SCSC- YAMW-L YAMW-B YAS- WMMWY-CSC SL-AW WC- CMCSAC-A MC-LMW-B SCC-BWM MML- ASAC-LL-SA-YY- L-YWYS A-AW BM-Y L-BMM- LMWB-MMW B- L-MCA-CCA-AWBB W-CL SS-LW A(21/115) B(22/193) C(22/58) L(15/16) M(22/50) S(21/92) W(22/49) Y(15/28)  (LTLM=23, LA=40, homes=32) ATW
		"B H M H H W B B W H M H H M W B W H H B W H B H W H B H W H B H W W H H W M M W M H W B",	// 28
		"B H M H H W B M H M W B W H H B W H B H W H M H H W M M W H W B W H W W H M M W M H W B",	// 29
		"B H M H H W H M H B M M B B M W M H M W B W H H B W H B H W H M H W W M H W H B W W H W",	// 30
		"B H M H H W H M H B M M B H H M H B W H H M H W H B H B B W H H B W H B H W H M H H M B",	// 31
		"B H M H H W H M H W W M H M W B W H H B W H B H W H B B W W H H W M M B M W H B W W H W",	// 32 T 5120 8-Spliced (Score=8031550, COM=138, LR=4, ATW=391, music=585/159/47/18, LWM=45)  BYA-BBB B- CASA-YM WC- LCAM- A-W- YS-A- YAMW-SM-YMCS-BWBW MML- L-LYCLM-WBBWC-Y SYS-ASAC- CCLSS- MB-Y WBWL-CM B- WMMM-BBL- CW-B YCLS- AWWB-BS-Y SW-YS A-L- CCAS- MBLL-ASAA-WWBM-WYAC-CC L-WLWB-YAMBM- CLWYSL-ACLS CW-CAAC A-B CM- WMSY-AW A(22/108) B(22/138) C(23/69) L(17/31) M(19/45) S(18/67) W(23/90) Y(16/37)  (LTLM=15, LA=31, homes=29)
		"B H M H H W H M H W W M H M W B W H H B W H B H W H B H W H B W H M M B B H H W W H H W",	// 33
		"M W B B H B M H M M B M H B H M H B H M H B W H M B H H W B M H W B H W H B B H H B H B",	// 34
		"M W B W W B M W H B H M H B W H M B H B W B H W H B B H H B W H B M H M M B M H B H W B",	// 35
		"M W B W H W M M W H B W W B B W H B M W H M M H B B M M B B W B B B M W H B H M H W W B",	// 36
		"M W B W H H B W B B B M W H B H M H B W H M M W H B B H H B W H B M H M M B M H B H W B",	// 37
		"M W H B B W H B B W B H B W H M B H H M W W M H B H M W M H M B M W H M M H B B B M M W",	// 38
		"M W H B H M M H H M H B W B B W B H B H W W H H W M M H M W H M M H M M H M W H M H W B",	// 39
		"M W H M B M B M W H H B W B H W H M M W M M B M B B H M W M W B B W W H W W H B B H W B",	// 40
		"M W H M B M M B H B B M M H B W B H W H M M W M H M W M M W H B H M H B W W H W W H M B",	// 41
		"M W H M B M M B H B M M H M W M M W H W M M H B W B H W H M M H H M H B W W H W W H M B",	// 42
		"M W H M B M H M W H W M H B H B M M H M W H H B W B H W H M M H H M H B W W H W W H M B",	// 43
		"M W H M B H M B B H M W M W B B W W H W W B M B H B M M H M W H H B W B H W H M M B M B",	// 44 T 5056 8-Spliced (Score=8031770, COM=128, LR=3, ATW=392, music=594/161/55/13, LWM=44)  YC-YY CW-B WBWM- BWWBM-CCY MB-WL- SASA-A WBB-LW MB-BW YCA- MC-BBWL-YYAY L-LLMB-SSL-SASAS-AMMC A-YWBL-AW YLCC- CMBBBM-ASY-CY WBB-AAA-SYC Y-SC- AWLW-AAMY-CL W-CL- CSS-S-AASC- SM- CC-BL-WM-BW YMYC- BC-YS- SMSM-A L-LW-AAS W-YY CS-SS A(22/114) B(21/68) C(22/81) L(15/29) M(16/44) S(22/105) W(20/48) Y(20/105)  (LTLM=24, LA=35, homes=27) ATW
		"M W H M B H M H B H B M M W B H M W M W B B W W H W W B B M W H H B W B H W H M M B M B",	// 45
		"M W H M B H M H B H M H B H M W M M H H B W B H W H M M B M W B W W H W W B B M H M M H",	// 46
		"M W H M W B M M H B W B H W H M M W M H M W M M H M M B H M H B H M H B W W H W W H M B",	// 47
		"M W H M W B M H B H M H B H M H B W W B H H B W B H W B B M H M B M H M B M M H W H M B",	// 50
		"M W H M W B M H B H M H B H M H B W W B H H B W B H W H M H W W B M H M B M H M B B M B",	// 49 T 5088 8-Spliced (Score=8031645, COM=134, LR=3, ATW=392, music=587/141/58/18, LWM=49)  YC-LC A-MYAY- MS-MCYW-WYM WYC-SC SSS-CASLSC- WMC-BBL- YWY-BBLM CM- WBB-WW- BCM-YY- SMSSCW-AMWBMW-YAYM-AAM Y-BW B- LWWM- LCAASL-LL-AS-BW LA- CMWY-CY- AM-MLM- MSC-WC-B MB-CYW BB-LC- L-LS SC-AAC W-BMBB B- CLWB-WB-A-CS CSS-WYSY SS-SMW A(15/45) B(21/117) C(23/61) L(15/54) M(22/39) S(22/122) W(23/86) Y(18/63)  (LTLM=35, LA=37, homes=28) ATW
		"M W H M W M M W B H M W M H H M H B H M B B W W H W W B B M W H H B W B H W H M M B M B",	// 50
		"M W H M W M M H M M H W H M M H H M W M M H H B W H M M H M B M H M B B W W H W W H M B",	// 51 T 5120 8-Spliced (Score=8031845, COM=134, LR=5, ATW=392, music=618/128/72/16, LWM=50)  BB-WBY CW-L- MS-A WBBM-WLMW L-WC-CAM- SASA-MBBB W-BBBBBW- CMC-YYYMY- AAACA-MBBYC L-CYS- YCYWW- L-MY MWL-SCS L-WBBY-LLYSY- WWBM- Y-BW-YS- AWB-CL CCC-CASAS- L-YSC Y-Y W-MBLL- CSLCA-LW-SW-AML WMW-CSAS-CLM- WBWW-B-ASAS- AM-CSY SS-AMB A(18/97) B(24/153) C(21/59) L(17/40) M(17/42) S(20/88) W(24/88) Y(19/51)  (LTLM=10, LA=43, homes=26) ATW
		"M W H M W M M H M W M M H M M B H M H W M M H B W B H W H M M H H M H B W W H W W H M B",	// 52
		"M W H M H B B M W H H B W B H W H M H H W H B M H H M H B H M H B H M H B H M M B B M B",	// 53
		"M W H M H W W B B H W H M M B B B H M H B H M H B W W B M M H M B M H M M B M M H B H B",	// 54
		"M W H M H W W M H M M B M W B W B B W B H B B H M M H B H M H B H M W M H M B M H M M H",	// 55
		"M W H M H W W H W B M M H M B M H M M B M H B H M H B H M H B B H B W B H W H M M B M B",	// 56
		"M W H M H W W H W B M M H H M M H B W H M B H M H B H M H B H M M H M M H W H M M B M B",	// 57
		"M W H M H W W H W B H H B W B M M H M M B M B B H M W M H M M B H M B B M W H M M B M B",	// 58
		"M W H M H W W H W B H H B W H H M H H M H B H M H B H M H B H M M H M M H W H M M B M B",	// 59
		"M W H M H W W H W W H B M H M M B M H M W M H M B M H M W M M H H B W B H W H M M B M B",	// 60
		"M W H M H W W H W W H M M B B M W W M H B H M W M H H M H B W B M W H H B W B H W H M W",	// 61
		"M W H M H W W H W W H M M W W M H B H M B M H M W M H M B M W H H B W B H W H M M B M B",	// 62
		"M W H M H H B B H M B B W W H W B B H W H M M W M M B M B B H M W M H M B M W H H B H B",	// 63
		"M W H M H H B M M B M H M M B M B M H M B B W W H W B B H W H M M H H M W M M H H B H B",	// 64
		"M W H M H H M W W M H B H M W M H H M H B W B M W H H B W B H W B W H W W H M M B M M W",	// 65
		"M W H M H H W M M W H W B W B M B H W B W W B H M M H B H M H B H M W M H M B M H M M H",	// 66
		"M W H W M W H H B W B H W H M M W M M B M B B H M W M W B B W W H W W H H B M M B H W B",	// 67
		"M H M B M H B H M H B H M H B W W H W W M H W M H B B M H M M H H B W B H W H M M B M B",	// 68
		"M H M M B B M B M W H M M B B H M W M W B B W B B W B H B H W W M H B H M M B B B H W B",	// 69
		"M H M M B B H M B B H M W M M H H B W H M B H M B B W W H W W M H W M M H W H M M B M B",	// 70
		"M H M M B H M H B H W M M W M M H H M M H B W H M B H M H B H M H B M B H W H H M B M B",	// 71 T 5120 8-Spliced (Score=8031615, COM=131, LR=3, ATW=392, music=571/147/58/16, LWM=55)  BB-WBY- MYM-LS YC-A Y-BLL- AACAA-LS- MB-WB WLWM- WYL-AASA-A SASA-MBBB-AW W-CL CSS-LWBW B- CYLC- L-YCC CSC-YWYC- LWWS-CC LS-CLW WC- YLLY-SSY CS-BBL- W-BMBL- Y-BSMW- MYWB-MM WBWM- SMCMW-Y L-M-AAS- SMC-SAAS- B- AASAA-WYL Y-SS CCC-WWS-AMB A(21/135) B(20/93) C(21/81) L(19/33) M(16/34) S(23/86) W(23/73) Y(17/36)  (LTLM=12, LA=81, homes=31) ATW
		"M H M M B H M H B H W M M W H H B W H H M H H M H B H M H B H M H B M B H W H H M B M B",	// 72
		"M H M M B H M H W M W H M M B B H M W M H M M B H M B B W B B W B H B H W M H M M B M B",	// 73
		"M H H M W M M H H M M H B W H M B H M H B H M H B H M B H M H B H W H B H W H H M B M B",	// 74 T 5120 8-Spliced (Score=8031775, COM=123, LR=4, ATW=392, music=592/157/61/12, LWM=54)  W-MY- YLY- MLWWB-BC SL-AMLA-A CAAAA-WBY- LA- L-LC CAAS-SCSS- CMM-WYC A-L- SAAC-CL SAA-Y- AASAA-WWW WS- WBB-BW YMW- BWC-A- SS-M MMW- SMB-CL Y-CYW B- YYM-BMM- LCYW-BYA- LYSYL-B YLLM- SS-SLWBL- MWMBWWB-B B- CCYW- MBBMB-A Y-CS YC-SSY CS-BCMB A(22/105) B(22/136) C(19/52) L(17/21) M(19/69) S(20/89) W(21/87) Y(20/33)  (LTLM=15, LA=44, homes=34) ATW
																																																//		T 5120 8-Spliced (Score=8031650, COM=134, LR=3, ATW=392, music=589/142/55/18, LWM=56)  BB-WBY- YML- SLWWS-BC A-AW L-A YAYY-YWB B- CYA- AACC-A SCLSA-MM WBMW- CASW-BW-B B- BCAACA-WMB WW-M CM- SSYWLA-SL- BWWBML-LSSLS- MC-A- SLSA-AAMYCW- BYAS-CL MWC-M YAYM- L-BBWM- Y-SYLL- SSY-CM B- AYW-M CM- YAMBB-SM B- YML- MC-WLA-SS W-M-CMW A(23/102) B(21/158) C(17/24) L(16/20) M(23/71) S(20/91) W(22/47) Y(18/76)  (LTLM=15, LA=42, homes=34) ATW
		"M H H M W H M M H B H B M B B M H M W H B H M H B W B B W B H B H W W M H B H M M B M B",	// 75	T 5088 8-Spliced (Score=8031565, COM=132, LR=5, ATW=392, music=571/153/55/18, LWM=55)  W-WBY- YYAM- AWLA-BML-ASAC- L-CAASC W-LMM- CLWM-BW B- CYSYW-SS W-M-CAM-CS L-BBMW- BWC-WBY CW-MMM- BWB-BW YSA- MMM-BWBLL- SS-Y LWY-L Y-M CMM-WMS MWL-AW BBW-LM- BLL-Y- YCYWB-AAAAAC-SAAS L-BYCLY- MB-BBMC- YC-A W-SCLC-LSS-CSSYS-BMWMB A(18/73) B(23/151) C(18/59) L(18/38) M(24/61) S(18/78) W(23/73) Y(17/38)  (LTLM=18, LA=32, homes=27) ATW
		"M H H M W H H B W H H M H H M H B H M H B H M H B H M B H M H B H W H B H W H H M B M B"		// 76
	)

	val callings41a = List(
		"B B B H M W B W H H B W B M H H B B H W B H H M M B H W W B W W H W W M H B H M W",	//
		"M W H B H M M B H H W W H W W B H B W B M M W M M H M M B B M B M B B H M H W W B",	//
		"M W H B H M M B H H W W H W W H B M M H B W B M M W M M H M M B B W B H M H W W B",	//
		"M H M B M B B H W H B W B M M W M M B H B W W H W W M H B H M M B H B M M B H W B",	//
		"M H W B H M H B W W H W W M H B H M M B H W B M M H B W B M M W M M H M M B H W B"		//
	)

	val callings41b = List(
		"B B B H M W B M M H H B B M W B W W H W B M H H M H H M M B H B M B H M H B H M W",	//
		"B B B H M H B W W H W B M H H M H H M H B M M H H M M B H M H B H M M B B B H W B",	//
		"B B M H B M B H M H B H M H B H M M H H M H H W H M H B W W H B B M M H H B B M B",	// T 5120 8-Spliced (Score=8031560, COM=128, LR=4, ATW=392, music=590/152/49/18, LWM=53)  BWB-BW BBBB-AAC W-CL- AWBW-Y SCC-WLM Y-AYL- AWLA-BLYL- AYMMM-WB YWM- SASA-WMW- MSM-LW WS- BLA-LYSYSY W-WMMMW B- SM- L-CASLSC- YSA- BC-SCC- SY-YM MMW- Y-AMMC A-CY YY-AW B- SLSA-WB WBWMM-BBYA-MBBB L-SAASC- CM- MYAC-SS LM-SS W-CSSW-BBB A(20/98) B(24/170) C(15/42) L(14/20) M(23/60) S(23/85) W(23/96) Y(18/19)  (LTLM=25, LA=59, homes=32) ATW
		"B B M H W W B W W H W B B M H W H B H M M B H H B M M H H M H H W H M W B H M M H",	//
		"B B W H H M H B W H H W H M H B W W H W B B M H H M M B H M H B H M M B B B H W B",	//
		"B M H W H M H B W W H W B H M M H H M M B M M H H W M H B M B H M H B H M M B M B",	//
		"B H M H H M H H W H M H B W W H W B H H B M M H H W M H B M B H M H B H M M B M B",	//
		"M H W M H B B M H M M H M M H H W H M H B W W H W B B M M H B H M H B H M M B M B",	//
		"M H W W M M H W H M H B W W H W B B M M W M M H M M B H B M B H M H B H M M B M B"		//
	)

	val callings40a = List(
		"B B B M B B W H B H B H M H W H B W H M M B B B M W M H W B B W H M H B H W W B",	// 188
		"B B B M B B W H M M W W H B H M H W H B W H M M B B H H W B B W H M H B H W W B",	// 199 T 5024 8-Spliced (Score=8031555, COM=125, LR=6, ATW=392, music=583/148/57/15, LWM=57)  WBB-BW BM-WWWWS-LW BWC-BBB-BYCYC Y-Y MY-AW YCYSS- CLCAC-SL L-A YWBB-WC-AAM LA- AWM-BM- AAAAAA-LWBBL- LS-AASC- LYA-CS SL-AW WS- MWMSM-LA-WMB Y-SMW Y-M B- MLY- YCC-B BWB-M SC-ASC-ASAC- BWS-CAASC- AWLMS-SC- BBLWW-SCYSCC-WLMS-Y A(24/119) B(22/121) C(21/50) L(15/14) M(15/51) S(21/94) W(24/102) Y(15/32)  (LTLM=29, LA=39, homes=27) ATW
		"B B B M B B W H M M W W H H B B W H M H W H B W H M B H W B B W H M H B H W W B",	// 192
		"B B B M B B W H M M W W H H B M W H B W H M B H H W H M B B B W H M H B H W W B",	// 191
		"B H M W W H B M B H H W W M H W H B W W B B W H H B W H M H B H W B M M W B B B",	// 186
		"B H M W W H B M B H H W W M H W H B W H M M W B M B B W H H B W H M H B H W W B",	// 197
		"M B M B B M W M H W W M H W H B W W B B W H H M B H W B M M H M W H M M B B B B",	// 189
		"M B M B B M W M H W W M H W H B W H M M H M W H M M B B M B B W H H M B H W W B",	// 192
		"M B M M W H B W B M M B B M B B W H M M W B B W W H H W M M H M W M M B H W W B",	// 186
		"M B M M W H B W B M M H M W B B W W H H W M M W B M B B W H B M W M M B H W W B"		// 196
	)

	val long = List(
		"M M W M M W M M W M M W M M H M M H M M W H M M H W M M W M H M M H M M W M M W W H M H W M M W M M W W M M H H M M H",
		"WHH MHH MHHH WHHH"
	)

	// F(2) 6048 8-Spliced (Score=8065811, COM=157, LR=4, ATW=385, music=453/69/42/12, LWM=79)  A-B-YAS-YWY- YC'WWBW' SW'YMM- YS-LWY L-WS-YCS- Y-CC' CYC-YAS-CSLC-WWBM-B-C-Y'Y L-YAYM-A CY-SS'C' CSS-SSCC W-YLW MS-SS-YM- LYAMYC- SSCS'L' MLLYCW' MBBYC'W- ACC-Y-B-AMWLM-M-S-WBBBBW-B-CSA-MCC- LMSC- SAY- CY-A- LC'CY' L'YCC- YY-YAMY- SLL- CW-AACAS-ACY-SC'WB L-YAS-CASC-LM'C- CAM-YS YSS-CY- A(19/61) B(13/17) C(38/99) L(17/18) M(17/23) S(31/66) W(18/43) Y(36/126)  (LTLM=21, LA=50, homes=28)
	val longAllton = "WWWH M'H' W'H MMMH BH' WWMMM WB' MMMF'H' MMMFHH W'H'H' W'H IWWWM WWWMHHH MH W'H' M'H WHH WWWB' MMMF'H WWH"
	val longGoldthorpe5partShortened = "V'WIF' II'H' I W M' V'VV'WIF'H' V'W'F BB'F MW' M'W VV'B VI'F'HH'H"

	// F(10) 9760 8-Spliced (Score=8055272, COM=240, LR=3, ATW=350, music=457/91/41/5, LWM=187)  LMW'L-SS-L'B-B'CCL' L'B'SY-C'B'C-W' CM' L'WWW C'B-B'L-CC-L'C- B' B- S'L'AA-W-S'AW-LC-C'YA'C-SL-B'S-W-S'BB'S- B' B- A(20/7) B(65/151) C(60/53) L(55/70) M(10/30) S(45/66) W(40/70) Y(10/10)  (LTLM=38, LA=40, homes=10)
	val longGoldthorpe5part = "V'WIF' II'H' M'M'I M'M'WH'H' M' V'VV'WIF'HH'H V'W'F BB'F MW' M'W VV'B VI'F'HH'H"

	// F(2) 7520 8-Spliced (Score=8068897, COM=187, LR=5, ATW=392, music=372/80/30/10, LWM=145)  AW- YM-W WBBW-W WW-SS S-B-W-YA-L-LLLWM-W-SLL-L-M-WBL-SS-WBM-CAAAA A-SCYL-L W-B-SS-LM-CC-S-YMYC-B-SY L-B-Y-Y-Y-C-Y-S-YL-B-W-M-W-AL-L-CSYL-W-M-WM-LM-WLY CW-B-B CMY-AMM-L MY-ACAS W-B-CYC YW-Y-Y-S-L WBY-B-AY-A MWY-YW-CAY-CY-CAC-W-M-ASC- W-WBBLM-C-CY MY-CY- YWM- MML- W-SCY SCC-C-B-W- B- WBYL- W-CASC-LMW-CSYL-CY- AAAAAC- SYA- YC-CSY SSC-C-CCAA A-W- AL- YWBYC- L-WC-C-AW-W- A(28/57) B(20/8) C(38/57) L(27/28) M(22/28) S(24/45) W(38/105) Y(38/44)  (LTLM=39, LA=46, homes=32) ATW
	val longHLJames = "H VV BVVW MI BVVW MV MWWW MMFV MWWW MMFV MW I MVVW MI BVVW MV MWW FWW MMFV MWWW MMVVW MIVH MMWWHHH MMWWHHH MMWWHHH MMWWHHH MMWWH"

	// F(6) 8160 8-Spliced (Score=8065217, COM=214, LR=5, ATW=392, music=392/102/25/4, LWM=142)  L-W-S-C-WWBW-CL-S ACLSS-YSC- B- YYA-AC-AA-BWM-SW-CW-A-CL- SM- YLW-AS-C-C-SM C-LYS LY-YW L-SCY- CM- AA-YCL M-C-BMBB-B BWM-LC-WWB BB-YWL- B- S-SA-BLY-C-YAMW-LYM-A-A- CM- C-M- Y-CS CS-A-CML-AM- BLW-SA-WB-SW-BM- SW-WM-A-CAM-BY-WB-A-WWWB-WW- Y-M-AS-A-M SC-BCS-M-A-CW-SC Y-Y WBWC-Y- SS-BW Y-M MB-WB-CCAA- SS-M BWB-BW-SM WW-SW-BS-BMB-WB-BS-Y CS-Y Y-BBB BWB-Y- Y-SS SS-SL-M-W- Y-M-B Y-SW-M-MS- BM-BC-BW-AC-SAM-M SS-M A(26/28) B(41/50) C(32/33) L(16/36) M(32/55) S(41/84) W(40/67) Y(27/39)  (LTLM=29, LA=108, homes=41) ATW
	val longHLJames2 = "MI MWVF MHH VI MWVF MHH VI MWVF MHH VI MWVF MHH VI MWVF MHH VH BBBWH B MBBH W BBB MBBBH BW BBB MBBBBBH BBBWH BBW BBB MBBBBBH BBBWH BW BBWH BBW BBB"

	// F(2) 8416 8-Spliced (Score=8069696, COM=226, LR=4, ATW=392, music=380/101/25/4, LWM=150)  CSLC-AS- AAM- AW- ACA-L-AW-SSC-S-B-S-BWW-CMWY-MBB-CW-W BBM-C- ASY- SS-C-LWWM-LA-C- YLC-AC- ASY- AW- CC-L-SCYSY-MC-S-B-S-SYWY C-LMC ML-LSS-CSY-A-C- ACY- SS-C-MWM-LSSCS-C- YLS-YW- CSYW- B- WW-W-LCCY-SY-S-C YSW-S-CMBM-W YL-WM-MBLW-MY-S- LLC- CS-C-AAM-B-S- AASCW-AC- CM- AL- ASA-L-B-W-S-B-S-A AMBM-W WBW-BBBL-CW-A-C- WC- CS-S-MB WMC-CYCW-C- M-WYA- YMW- B- Y-AM-LSL-SSC-S-B-C-A AA-A-BY-L S-W BBBL-S- AL- SS-C-YWYCYC-Y WYA-S- A(33/37) B(25/31) C(47/83) L(24/20) M(24/27) S(47/127) W(35/25) Y(28/30)  (LTLM=29, LA=62, homes=42) ATW
	val longSegar = "IHHH BVVWFIM VF W VFHH BI BFH"*5

	//val calling = callings("agr")
	//val calling = callings("mbd0")
	//val calling = callings44(2)
	//val calling = long(1)

	val calling = longSegar

	// agr: T 5120 8-Spliced (Score=8032665, COM=135, LR=4, ATW=392, music=723/186/70/16, LWM=38)  W-CASLSS- YA-YCSYC-SAY-MBB-YYYC-B CAAAA-SAA-C CW-MC MY-SAAC A-Y-W-B-SC-SAY-L LLLWL-SA-M-L- YCCW- BBWM-WBW-WW- B- YWM- W-MSC- CL-B MBL-MCYW-CLSA AS-B-L-BW-MW-MS- C-MWBW-LYC C-MYAY-SLM- M-Y-B L-YM B- SW-B BB-A L-MWB-CY- LMBM- WBLM-M-WMW- BS-W- B- B- A(18/53) B(24/140) C(20/37) L(17/25) M(22/98) S(17/59) W(23/252) Y(19/59)  (LTLM=18, LA=49, homes=28) ATW
	// agr: T 5120 8-Spliced (Score=8032640, COM=140, LR=2, ATW=392, music=719/189/65/17, LWM=34)  W-WMB B- YA-YL SYLW-Y ML-MYC-B-YS YS-CAA-MW-CLCCA A-L CW-WL-L-B-CC-L A-SACC-SA-M-B YCA- LA- WWBW-L Y-AYW- ASAAS- WS- W-MWW- BS-WYSY-S-CYSCY-LA-MC-M-YL-W- BWM-SSYSS C-CM-W-B CM- LW-CC-B BLA-CSY- YMB-AMB-MWM-C-MC- ASY- WBLM-L CSC-SW- MBBL-W- B- YWBW- A(18/70) B(18/91) C(24/49) L(17/36) M(18/72) S(20/90) W(25/261) Y(20/50)  (LTLM=18, LA=32, homes=29) ATW

	//override val seed = Some("F(2) 8416 8-Spliced (Score=8069696, COM=226, LR=4, ATW=392, music=380/101/25/4, LWM=150)  CSLC-AS- AAM- AW- ACA-L-AW-SSC-S-B-S-BWW-CMWY-MBB-CW-W BBM-C- ASY- SS-C-LWWM-LA-C- YLC-AC- ASY- AW- CC-L-SCYSY-MC-S-B-S-SYWY C-LMC ML-LSS-CSY-A-C- ACY- SS-C-MWM-LSSCS-C- YLS-YW- CSYW- B- WW-W-LCCY-SY-S-C YSW-S-CMBM-W YL-WM-MBLW-MY-S- LLC- CS-C-AAM-B-S- AASCW-AC- CM- AL- ASA-L-B-W-S-B-S-A AMBM-W WBW-BBBL-CW-A-C- WC- CS-S-MB WMC-CYCW-C- M-WYA- YMW- B- Y-AM-LSL-SSC-S-B-C-A AA-A-BY-L S-W BBBL-S- AL- SS-C-YWYCYC-Y WYA-S- A(33/37) B(25/31) C(47/83) L(24/20) M(24/27) S(47/127) W(35/25) Y(28/30)  (LTLM=29, LA=62, homes=42) ATW")
	override val seed = Some("T 7584 8-Spliced (Score=1048, COM=205, LR=4, ATW=381, music=484/115/40/5, LWM=119)  AY-AS- YSLS- B- Y-CC C-LA-CY-S-ASACA-S-YCY-W YL-C MY-CY C-A-S- ACCC- CS-C-AW-LA-S- YLC-YW- YAS- AW- WW-W-LSCY-W-C-AW-S-BC AA-CYWY-BMB-L S-SYC-S- AYC- CS-C-YSA-B-S- M-SA- YCSL- YWYSW- ASCW-L-SM-W-S-AW-S-YW-A-S A-A-A-C- LLC- SC-S-B-M BBYA-S- AY-AMM- YWM- B- Y-SY-B-CY-C-C SAC-S-SCW-LYWB-MW-WWM-MBM-YM- WC- CS-S-AYYM-AL-S- AASLC-CA- AAM- CAY- Y-L-B-W-C-B-S-CA-BMBL-S A-A-A-C- LA- CS-C-WS-SYA-S- A(42/111) B(16/29) C(43/93) L(17/21) M(16/16) S(43/122) W(25/29) Y(35/63)  (LTLM=31, LA=64, homes=40")

	//val methods = List(london, superlative, hainault, cornwall, ytterbium, mareham, lancashire, bolonium, glasgow, bristol)
	//val methods = List(london, superlative, yorkshire, cornwall, ytterbium, mareham, lancashire, bolonium, glasgow, bristol)
	val methods = List(cornwall, ytterbium, mareham, lancashire, bristol, london, superlative, cambridge)
	//val methods = List(cornwall, ytterbium, mareham, lancashire, bristol, superlative)

	//override lazy val seedProvider = new OriginalCompSeedMayBeFalse(this)

	//def generate() = reanneal(this)
	def generate(): Unit = reanneal(this)
	//def generate() = prettyPrint()
	//def generate() = assessMethods()
	//def generate() = compareCallings()
	//def generate() = new TargetedSearch(this).varyFromSeed()

	//override def acceptNode(node: Node, leads: List[Lead]) = node.methods.forall(_==bristol) || node.music(0)>0

	def scoreFn(comp: Composition) = longLengthScore2(comp)

	def longLengthScore2(comp: Composition) =
		ScoreFactory.balanceScore(comp, methods.size)*2 +
				comp.atwScore*2 +
				comp.music(0)*1 +
				comp.length/16 -
				comp.falseScore*50

	def longLengthScore(comp: Composition) =
		/*comp.methodsUsed.size*100000*/0 -
				comp.falseScore*10050 + (if (comp.falseScore==0) 500 else 0) +
				ScoreFactory.balanceScore(comp)*20 +
				comp.atwScore*150 + (if (comp.isAtw) 500 else 0) +
				comp.length*1 -
				- comp.longestNoComRun*5 +
				//5*(comp.music(0)+comp.music(1)+2*comp.music(2))
				1*comp.music(0)
	//2000/(comp.falseScore+1) - 10*comp.falseScore

	def longLen(comp: Composition): Int =
	{
		val length = comp.length
		if (length<10000)
			(length-10000)/2
		else
			0
	}

	def atwScore(comp: Composition) =
		comp.methodsUsed.size*1000000 +
				comp.atwScore*250 + (if (comp.isAtw) 500 else 0) -
				comp.falseScore*250 + (if (comp.falseScore==0) 500 else 0) +
				ScoreFactory.balanceScore(comp)*20 +
				(ScoreFactory.strictLenScore(comp)*3) -
				comp.longestNoComRun*20 +
				//5*(comp.music(0)+comp.music(1)+2*comp.music(2))
				6*comp.music(0)
				//2000/(comp.falseScore+1) - 10*comp.falseScore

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

	//override lazy val musicDefs = Array(new StandardMajorMusic(), new Music56Rollup(), new MusicLB(5), new Music65Rollup(), new MusicQueens())
	override lazy val musicDefs = Array(new MusicCompLib, new MusicLB(4), new Music56Rollup(), new Music65Rollup())

	//override lazy val musicDefs = Array(new MusicCompLib, new MusicMultiRun(4), new MusicCompLibMajorCombinations)

	override lazy val calls = List(Major.Bob, Major.Single)


}