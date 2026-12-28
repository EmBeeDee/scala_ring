package net.snowtiger.spliced

import net.snowtiger.ringing.{NamedMethod, Row}
import net.snowtiger.spliced.composition.Composition
import net.snowtiger.spliced.generator.SplicedGenerator
import net.snowtiger.spliced.score._
import net.snowtiger.spliced.search.SearchDefinitionBase
import net.snowtiger.spliced.tables.{Lead, Node}

/**
 * @author mark
 */

object PPE3Part extends SplicedGenerator with SearchDefinitionBase
{
	val bristol = NamedMethod("Bristol", 8, "-58-14.58-58.36.14-14.58-14-18", "18")				// mx, cps
	val cornwall = NamedMethod("O Cornwall", 8, "-56-14-56-38-14-58-14-58", "18")						// l, cps
	val lessness = NamedMethod("E Lessness", 8, "-38-14-56-16-12-58-14-58", "12") 					// f, B
	val superlative = NamedMethod("Superlative", 8, "-36-14-58-36-14-58-36-78", "12") 		// b, E
	val yorkshire = NamedMethod("Yorkshire", 8, "-38-14-58-16-12-38-14-78", "12")					// b, B
	val london = NamedMethod("London", 8, "38-38.14-12-38.14-14.58.16-16.58", "12" )		// f, BD
	val cambridge = NamedMethod("Cambridge", 8, "-38-14-1258-36-14-58-16-78","12")

	//val calling = "BWH WW B B B MHH BHH B B" // Alpha
	// T 5088 6-Spliced (Score=6002142, COM=114, LR=3, ATW=255, music=199/66/40/18, LWM=96)  CBB-BL-C- CCLL-YL@@Y-YSS S@-B@-@C-BC L-@YYY- B- LCB-@Y- @SYLS- CBCS-@S SS-BLL @(27/13) B(27/38) C(27/42) L(27/63) S(27/28) Y(24/15)  (LTLM=16, LA=20, homes=9)

	//val calling = "BWH V'V'WW B B B MHH BHH B B" // AlphaSplit
	// T 5952 7-Spliced (Score=7010970, COM=135, LR=5, ATW=316, music=166/51/31/9/3/0, LWM=122)  YC-BE-E- OELE'ESSS S'O-CCLSY-YEC-BEL EOB-OOEO-BBL E-LY- B- LOB-OO- CYCCCYC- OBOS-SS SS-CY B(24/18) C(30/11) E(30/38) L(18/7) O(33/38) S(30/38) Y(21/16)  (LTLM=10, LA=37, homes=10, balance=54%)

	//val calling = "B H H W B B B B H H W B M W W" // Beta
	// T 5088 6-Spliced (Score=6002161, COM=123, LR=4, ATW=266, music=200/63/45/15, LWM=93)  CBCS-SY- LLS- @Y@S-CLC-Y@ @Y-SL-BLCCB-LC C@- B- BBBCBB-SYY S@-@LS-Y-L @@YS-L @(27/19) B(27/18) C(27/56) L(27/62) S(27/27) Y(24/18)  (LTLM=9, LA=21, homes=9)
	// T 5088 6-Spliced (Score=6002952, COM=114, LR=3, ATW=257, music=215/66/42/24/0/0, LWM=94)  LCCY-SS- C@- BBBCL-SYY @@-@S YS-SC-BLL LCB-CC- LYL- BY-B YY-B@S-BS SC-@LY@@-L @(24/14) B(27/22) C(27/58) L(27/73) S(27/33) Y(27/15)  (LTLM=8, LA=23, homes=10) [2163 moves/s]
	// T 5088 6-Spliced (Score=6002967, COM=117, LR=3, ATW=253, music=226/66/45/24/0/0, LWM=89)  LCCY-SS- CY- BBBCL-SSY YY-B@-SC-BBL LCB-LSY@L- C@- @C-B @Y-LSS-BLCC-@LY@@-L @(24/11) B(27/22) C(30/48) L(30/95) S(24/36) Y(24/14)  (LTLM=19, LA=19, homes=8)

	//val calling = "B H H W B B B B V'V' H H W B M W W" // BetaSplit
	// T 6336 7-Spliced (Score=7011128, COM=153, LR=4, ATW=320, music=191/60/34/18/5/0, LWM=121)  SY-YC- B- OBEOB-E YS-CE-LO OO-OE OO-O'SSYSYS Y'SCEC- ECCSY- LOBBBB-E CY-SLOLL L-BS CL-OEELEE-B B(27/16) C(24/6) E(33/29) L(24/9) O(36/70) S(30/31) Y(24/30)  (LTLM=15, LA=33, homes=12, balance=66%)

	// T 5088 6-Spliced (Score=6002658, COM=120, LR=2, ATW=254, music=240/90/44/24/0/0, LWM=89)  LCCS-BBC- CY- @L-B YY-BS-SC-BBL LCB-C'C LLCC'SY@L- C@- SY@Y-SS@ S@-@LS-Y-L @C-L @(24/17) B(21/22) C(36/72) L(30/96) S(27/24) Y(21/9)  (LTLM=9, LA=30, homes=10)
	// T 5088 6-Spliced (Score=6002649, COM=120, LR=2, ATW=245, music=246/90/45/24/0/0, LWM=88)  LCCS-BBC- CY- @L-CLL-BS-SC-BBL LCB-C'C LLCC'SY@L- C@- SY@Y-SS@ S@-YY C-Y-@LC-L @(21/15) B(18/20) C(42/80) L(33/100) S(24/22) Y(21/9)  (LTLM=9, LA=30, homes=9)
	// T 5088 6-Spliced (Score=6002652, COM=120, LR=2, ATW=247, music=244/90/45/24/0/0, LWM=88)  LCCS-BBC- CY- @L-CLL-BS-SC-BBL LCB-C'C LLCC'SY@L- C@- SYSY-SS@ S@-YY L-Y-L @C-L @(18/12) B(18/20) C(39/76) L(36/103) S(27/24) Y(21/9)  (LTLM=9, LA=30, homes=10)

	//val calling = "M M H B B B B M H H B B M H W" // Gamma
	// T 5088 6-Spliced (Score=6002176, COM=117, LR=5, ATW=264, music=212/78/39/18, LWM=93)  C-B-YL- BBBLL@-YC-BY-BBB CL-SS S@S-LS- Y@YS@S@- L@SSL-BY-YS L-YC- @Y@@-CCCC @(27/12) B(27/38) C(24/58) L(24/43) S(30/41) Y(27/20)  (LTLM=19, LA=27, homes=8)
	// T 5088 6-Spliced (Score=6002177, COM=114, LR=5, ATW=263, music=214/78/39/18, LWM=92)  C-B-YL- BBBLL@-YC-BY-BBB CL-SS S@S-LS- YSY@@S@- L@SSL-BY-YS L-YC- @Y@@-CCCC @(27/12) B(27/38) C(24/58) L(24/43) S(30/43) Y(27/20)  (LTLM=19, LA=27, homes=8)
	// T 5088 6-Spliced (Score=6003063, COM=120, LR=5, ATW=259, music=215/78/40/18/2/0, LWM=91)  C-B-YL- BBBLL@-SC-BY-BBB CL-SS @YS-LS- Y@Y@@S@- L@SSL-LY-CB L-YC- @Y@S-CCCC @(27/16) B(27/38) C(27/60) L(27/43) S(27/39) Y(24/19)  (LTLM=10, LA=25, homes=8)

	//val calling = "M M H V'V' B B B B M H H B B M H W" // GammaSplit
	// T 5088 6-Spliced (Score=6003276, COM=102, LR=5, ATW=258, music=225/96/38/18/2/0, LWM=93)  C-B-YL- BBBLL'LCBCC'@-YY @@-@S @Y-CB BLL-SS SSS-@Y@S- B- YY-LY-LYS-L@- BS-CCCC @(24/14) B(27/58) C(27/66) L(27/38) S(27/27) Y(27/22)  (LTLM=20, LA=26, homes=9)
	// T 5088 6-Spliced (Score=6003172, COM=117, LR=3, ATW=259, music=232/84/40/24/3/0, LWM=84)  L-LY @@Y-YL- LSSC'Y@YY@S @'S-CCCB-@L-SC-BBL C-YC- SLL- YS-B@-BSS-B@- @L-CCBBC @(27/37) B(24/34) C(30/80) L(27/34) S(27/34) Y(24/13)
	// T 5088 6-Spliced (Score=6002625, COM=111, LR=5, ATW=255, music=235/96/37/24/2/0, LWM=98)  C-L@ C-YL- BBBLL'LCBLLC'@-BY-YL-CB BLL-BC BB-SC- B- CC-SY S@-@S @SS-YC- BS-CCCC @(15/12) B(36/84) C(42/80) L(30/35) S(21/16) Y(15/8)  (LTLM=31, LA=31, homes=10)
	// T 5088 6-Spliced (Score=6002611, COM=129, LR=2, ATW=258, music=231/90/36/24/0/0, LWM=88)  L-CS-YY@S- LSSL'C LLCC'S-BY-@L-SC-BBL C-YC- B- BCB-S@ S@-@S @SS-Y@Y@- YL-CLLCC @(24/21) B(18/10) C(33/94) L(30/71) S(33/27) Y(21/8)  (LTLM=17, LA=22, homes=9)

	//val calling = "M M H WW B B B M H H B B M W W" // Gamma bis

	//val calling = "B W W B M B H W B B B B H B W" //Delta
	// T 5088 6-Spliced (Score=6001896, COM=117, LR=3, ATW=259, music=209/66/37/24/2/0, LWM=95)  LCCY-SS YC-B-L CBB-@LS-BS @@-@Y- BY-S@@ YY-YS @@-SC-BLL LCB-LSY@L- CBB-CCS-L @(27/15) B(27/20) C(27/42) L(27/84) S(27/34) Y(24/14)  (LTLM=13, LA=24, homes=9)
	// T 5088 6-Spliced (Score=6001879, COM=120, LR=3, ATW=260, music=218/66/41/24/0/0, LWM=94)  LCCY-SS LY-SYY @C-B @S-BSS-LS SY-@@- @L-CCB-SY Y@-SC-BBL LCB-CL- CBC@-BY@@-L @(27/13) B(24/22) C(30/64) L(24/76) S(30/31) Y(24/12)  (LTLM=13, LA=19, homes=9)

	//val calling = "B W W B M B H W B B B B V'V' H B W" //DeltaSplit
	// T 5088 6-Spliced (Score=6002648, COM=123, LR=3, ATW=254, music=244/90/44/24/2/0, LWM=92)  LCC@-BC-YLC-B @@-BSS-Y@YL-YS- SL-SSC-B@-YC-BLL LCB-L'C LLCC'SY@L- CBB-CCS-L @(18/12) B(24/28) C(39/66) L(36/111) S(24/19) Y(18/8)

	//val calling = "BV'M'FH W MWWH WW MH BV'M'FH W MWWH WW M" //DFM

	//val calling = "WH MMWH BH MMW' M'W MW"
	// T 5088 6-Spliced (Score=6001803, COM=120, LR=3, ATW=269, music=175/48/38/24/2/0, LWM=94)  @@@Y-C- @@S-CY-S-SLY@L@- SS-YS- BLLS-CLCL C-CBBL'YLC BCY'BBCBB-@SS L-@-YYY @(27/23) B(24/30) C(27/12) L(27/45) S(27/17) Y(27/48)  (LTLM=21, LA=29, homes=7)

	val dfm3part3 = "MWHH BHH WBBH MMH MWHH BHH BBH MMH"	// Don: T 5184 6-Spliced (Score=6009648, COM=132, LR=3, ATW=233, music=195/66/33/24/3, LWM=100)  O-Y-E- B- SY-OB B- B- CE-SCO-YE-OO- CCY-ES E-SO- O-Y-E- B- SY-OB B- B- CESCO-YE-OO- CCY-ES E-SO- B(24/14) C(24/17) E(30/18) O(36/108) S(24/27) Y(24/11)  (LTLM=54, LA=54, homes=16)
	//val calling = dfm3part3

	//val calling = "W H H M H W W M W W H M W M H W H MH"

	//val calling = "WHH WHH MMW MH WHH WHHH"		// Michael Maughan

	//val calling = "H'HH' M'M'BH WB M'MH' W MMWH"	// Leland Paul Reimer
	// T 5472 7-Spliced (Score=7011024, COM=144, LR=3, ATW=316, music=123/27/23/6/1/0, LWM=116)  EEY' B- LOBOO' O'YSLYY'OLEC-EO B- CL-YSO-BBOB'CCYS YSC-ES' LS-SCLY-EC SCS-LEOBB-E- B(24/25) C(24/16) E(24/23) L(21/11) O(27/22) S(27/6) Y(24/20)  (LTLM=18, LA=24, homes=9, balance=77%)
	// T 5568 7-Spliced (Score=7011216, COM=135, LR=3, ATW=322, music=127/25/21/12/0/0, LWM=116)  YSSLY' B- OBBOO' L'CYSC SYC'OLLC-EEE- BEEOO-SEC-BBB O'YCCEY-ES' ES-YYS L-OY-BOEL-L- B(24/23) C(21/9) E(30/20) L(21/15) O(27/24) S(24/20) Y(27/16)  (LTLM=23, LA=29, homes=9, balance=70%)

	val calling1 = "WW MMH WHH WHHH WWH WWH MHHH MMH MWH"
	val calling2 = "BB MBBB MHHH MMWWH"
	val calling3 = "WW MMH WWWH MHHH MMH MWH"   			// T 5568 7-Spliced (Score=7011258, COM=147, LR=3, ATW=322, music=125/33/26/6/1/0, LWM=115)  ELOBE-B-YCS SSC-B-OOBO- CL-E YE-L OBEEO-O- L-OBOE- B- YCSYCSY- L-SSYC YYY-EELOE- O-C-L- B(21/12) C(21/18) E(30/24) L(21/9) O(33/16) S(21/19) Y(27/27)  (LTLM=8, LA=27, homes=11, balance=63%)
	val calling3b = "WW MMH WWWH MHHH MB'F'MH MWH"
	val calling4 = "MWMMMWWMWMMMWHHHWMWMMMWW H"
	val calling5 = "MWMMMWWMWMMMWWMWMMMWW H"
	val calling6 = "MWMWMWHWWWHHWWMMWWMMWWMM H"
	val calling7 = "MWMWMWHHHWWMMWWMMWWMM H"
	val calling8 = "MWMWMWWMMMWMMWWMMWWMM H"
	val calling9 = "MWMWMWWWMMWWMMWWMM H"
	val calling10 = "MWMWMMMWWMMWWMM H"
	val calling11 = "WWMMHHMHHHMMHMW H"
	val calling12 = "WWMMHHMWWWMMHMW H"								// T 5472 7-Spliced (Score=7011223, COM=129, LR=5, ATW=321, music=106/21/25/9/0/0, LWM=120)  CL-YEO-SSS SSC-EOBBB O-SCSC- EEEOBE- CYC-Y-B-L LLLLEE-SCY CYS-OBOL E-CO- YCY-Y-E- B(18/12) C(30/25) E(30/23) L(21/23) O(21/0) S(27/17) Y(24/6)  (LTLM=13, LA=31, homes=9, balance=60%)
	val calling13 = "WWMMHHMWWMMMWMMHMW H"
	val calling14 = "WWMMHWWWHHMW H"
	val calling15 = "WWMMHWHHHWWHHMW H"
	val calling16 = "WWMMHWHHWWWHWWHHMW H"

	val dbwilson1 = "H' M'WWWH MH BH' M'M'HH WH'"			// T 5280 7-Spliced (Score=11130, COM=114, LR=5, ATW=318, music=146/39/30/15/2/0, LWM=102)  B' CCS'C-OEOLO-YCEYS-YYC- SSC-YSSS- EOOC-CS' YYS'LLLEEL E'EC- SECYY- OBBBBB-O' B(18/25) C(30/27) E(24/5) L(15/3) O(21/26) S(30/37) Y(27/23)  (LTLM=10, LA=49, homes=8, balance=50%)
	val dbwilson2 = "WMH' MM'HH W'M' WM'H'"						// T 5664 7-Spliced (Score=11375, COM=123, LR=7, ATW=325, music=126/39/27/3/1/0, LWM=125)  BBBEEO-CYY YSY-EOEO B' CLOOS-CYSC L'OOEL- YYCYSSS- SCYS'SCEC'LLLOB-E O'EOBBB B' B(27/47) C(24/19) E(24/13) L(18/9) O(30/14) S(27/13) Y(27/11)  (LTLM=18, LA=34, homes=9, balance=60%)
	val dbwilson3 = "MW'HH MH' MH WW'H' MHH' W'"			// T 5856 7-Spliced (Score=11095, COM=150, LR=3, ATW=317, music=98/15/20/15/0/0, LWM=139)  O-BBOE'B YCLCC- SECSC- CESYEY-CL' CSC-EY- BS-L LOOE'SLYSLS' E-YYCC- CLE' BBLOBB'OEOEO B(24/8) C(36/21) E(30/4) L(24/9) O(24/44) S(24/8) Y(21/4)  (LTLM=11, LA=30, homes=10, balance=58%)
	val rdsbrown = "WHHH MWHHH WHHH"									// T 4992 7-Spliced (Score=10955, COM=135, LR=3, ATW=313, music=99/23/15/10/0/0, LWM=108)  OOEO-YCC- SYYCYSY- EOBBBE- YCS-Y-O- CLSYC- LELOBL- CSCY-L- ESCSS- OBELEE- B(15/2) C(27/15) E(24/15) L(18/13) O(21/22) S(24/17) Y(27/15)  (LTLM=26, LA=26, homes=9, balance=55%)
	
	val calling = dbwilson3
	// Without London and Lessness:
	// T 5088 5-Spliced (Score=8575, COM=81, LR=7, ATW=245, music=169/48/28/21/2/1, LWM=104)  BS-CYS SCY-BBBBBB B' O-OC'CO- CSSCSCS- SCSY'CSC O'OBBBB-YYY YYY'OOO OOOO' B(36/43) C(30/17) O(36/60) S(30/38) Y(27/11)  (LTLM=15, LA=23, homes=9, balance=75%) ATW
	// T 4992 5-Spliced (Score=8575, COM=87, LR=7, ATW=245, music=167/48/29/21/2/1, LWM=102)  BS-CSY SCY-BBBBBB B' O-OC'CO- CSSCSCS- SCSY'CSC O'OBBO-YYY YYY'OOO OOOO' B(30/41) C(30/17) O(39/60) S(30/38) Y(27/11)  (LTLM=15, LA=23, homes=9, balance=69%) ATW
	// Without Cornwall and Bristol:
	// T 4608 5-Spliced (Score=8330, COM=93, LR=5, ATW=238, music=81/18/15/3/0/0, LWM=100)  SE-SYY YSY-CL' CCC-CCLSS'YYSS- LEC- ELEEEE'SCEC'S-YYS SYY'ELELLL' C(27/9) E(30/20) L(24/13) S(33/27) Y(30/12)  (LTLM=9, LA=22, homes=6, balance=72%)
	// Without London:
	// T 5088 6-Spliced (Score=10290, COM=48, LR=7, ATW=294, music=124/24/24/24/0/0, LWM=121)  E-Y'E- CCCCCCC- O-BBBBBB B' O-SE- OOOOOOO-E EEEEEE'SSS' SSS-SE- YYYYYYY' BS'E B(24/10) C(21/5) E(36/84) O(27/12) S(27/5) Y(24/8)  (LTLM=19, LA=44, homes=10, balance=58%) ATW
	// T 5088 6-Spliced (Score=10290, COM=51, LR=7, ATW=294, music=121/27/22/24/0/0, LWM=121)  E-Y'E- CCCCCCC- O-BBBBBB B' O-SE- OOOOOOO-E EEEEEE'SSS' SSS-EC- YYYYYYY' BS'E B(24/10) C(24/11) E(36/78) O(27/12) S(24/2) Y(24/8)  (LTLM=19, LA=42, homes=10, balance=66%) ATW

	//val calling = dbwilson3
	// Without London (same as his 6-spliced):

	//val calling = calling3
	// T 6144 7-Spliced (Score=7011515, COM=153, LR=3, ATW=329, music=114/33/27/0/7/0, LWM=134)  CL-SSESY-E SCY-LOBBB E-CCCY- ES-OBBOE-E EC-SYC- O-LC- ELY- LOLOL- CYS-EOEO E-EY- YSC-S-YYS- B(19/2) C(30/9) E(36/15) L(21/11) O(26/36) S(30/16) Y(30/25)  (LTLM=13, LA=37, homes=11, balance=52%)
	// T 5952 7-Spliced (Score=7011515, COM=132, LR=4, ATW=329, music=135/33/30/0/7/0, LWM=120)  SL-SSESY-SESY-LLC-CCCY- YO-OBBOO-E CYCS-SYC- O-EC- ELY- LOLOL- CCS-EOBEE E-EY- E-S-YYS- B(13/2) C(30/11) E(33/22) L(21/10) O(26/34) S(33/29) Y(30/27)  (LTLM=21, LA=27, homes=9, balance=39%)

	val methods = List(london, superlative, cambridge, bristol, cornwall, lessness, yorkshire)
	//val methods = List(superlative, cambridge, yorkshire, lessness, cornwall, bristol)

	//val methods = List(superlative, cambridge, yorkshire, bristol, cornwall)	// T 5568 5-Spliced (Score=8330, COM=120, LR=3, ATW=238, music=141/39/28/12/1/0, LWM=113)  OOBO-OY-YCC SSC-B-YSSY- OBOO-B-OC-O- CYS-OBBBO- B- CSSYYSS- O-SCSC YSY-SSYY- YCC-C-O- B(24/12) C(33/25) O(39/38) S(42/46) Y(36/20)  (LTLM=9, LA=25, homes=9, balance=57%)
	//val methods = List(superlative, cambridge, yorkshire, london, lessness)		// T 5664 5-Spliced (Score=8400, COM=138, LR=3, ATW=240, music=101/21/22/0/2/0, LWM=119)  LELLEE-YYESC-E E-YSYEC-EY- CL-CSY EC-SCY SE-E- L-LS- YSESY- SSCES- CCY-YE E-EC- SYS-S-L- C(30/6) E(48/25) L(21/12) S(42/39) Y(36/19)  (LTLM=10, LA=24, homes=11, balance=43%)

	//val methods = List(london, lessness)
	//override val seed = Some("PPE\\core7_gamma.txt")
	//override val seed = Some("T 5472 7-Spliced (Score=7011181, COM=141, LR=3, ATW=321, music=120/27/26/3/1/0, LWM=112)  SYSY-B-E L-EEC-OOBL- OBLLO-L CL-OBOBE-O- L-ELLOE- B- YCESC- E-SSSY YSY-CCCY- E-C-SYS- B(18/10) C(24/21) E(27/6) L(27/9) O(24/4) S(27/38) Y(24/32)  (LTLM=10, LA=36, homes=10, balance=66%)")
	//override def scoreFn(comp: Composition) = ScoreFactory.musicFinder2(comp)

	/*
	override def getExcludedLeads: Iterable[Lead] =
		List("12345678"->cornwall, "16482735"->bristol, "18674523"->bristol, "17856342"->bristol,
					"15738264"-> bristol, "13527486"->cornwall).
				map(p=> Lead(Row(p._1).permuteBy(Perm("15378264")), p._2))
	*/
	// 6 25 16578432 LLEELLL, 16578243 EELLEEE, 16578324 EELLEEE  atw=94 Map(E -> 12, L -> 9)
	override def getExcludedLeads: Iterable[Lead] =
		genEx("16578432","LLEELLL")++
				genEx("16578243", "EELLEEE")++
				genEx("16578324", "EEELLEE")
	/*
	override def getExcludedLeads: Iterable[Lead] =
		genEx("16853724","LLLEELL")++
				genEx("16854732", "EEELLEE")++
				genEx("16852743", "EEELLEE")
	 */
	
	private def genEx(from: String, methodStr: String) = {
		var revLeads = List[Lead]()
		var lh = Row(from)
		for (m <- methodStr.map(c=> methods.find(_.abbrev==""+c).get)) {
			revLeads = Lead(lh,m)::revLeads
			lh = lh.apply(m.plainPerm)
		}
		revLeads.reverse
	}

	override def scoreFn(comp: Composition): Int =
		//comp.methodsUsed.size*1000000 +
				//(if (comp.length>5088) 5088-comp.length else comp.length) +
				ScoreFactory.balanceScore(comp, methods.size)*0 +
				comp.atwScore*35 -
				comp.falseScore*85

	override lazy val musicDefs = Array(new StandardMajorMusic(), new Music56Rollup(), new MusicLB(5), new Music65Rollup(), new MusicQueens(), new MusicQueensRow)

	def generate() = reanneal(this)
	//def generate() = onenudge(this)

	/** Leads in the node passed as a convenience, to avoid cost of regen */

	override def acceptNode(node: Node, leads: List[Lead]): Boolean =
		node.startLH!=Row("15362847") || leads.exists(_.startLH==Row("16583724"))
}