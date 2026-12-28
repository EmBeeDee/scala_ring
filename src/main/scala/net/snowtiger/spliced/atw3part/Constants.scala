package net.snowtiger.spliced.atw3part

import net.snowtiger.ringing.{NamedMethod, Perm}
import net.snowtiger.spliced.score.MusicCompLib

/**
 * @author mark
 */

object Constants
{
	val MUSIC = new MusicCompLib()

	val superlative = NamedMethod("Superlative", 8, "-36-14-58-36-14-58-36-78", "12") 		// b, E
	val yorkshire = NamedMethod("Yorkshire", 8, "-38-14-58-16-12-38-14-78", "12")					// b, B
	val cambridge = NamedMethod("Cambridge", 8, "-38-14-1258-36-14-58-16-78","12")
	val bristol = NamedMethod("Bristol", 8, "-58-14.58-58.36.14-14.58-14-18", "18")				// mx, cps
	val london = NamedMethod("London", 8, "38-38.14-12-38.14-14.58.16-16.58", "12" )		// f, BD
	val cornwall = NamedMethod("O Cornwall", 8, "-56-14-56-38-14-58-14-58", "18")						// l, cps
	val lessness = NamedMethod("E Lessness", 8, "-38-14-56-16-12-58-14-58", "12") 					// f, B

	val NBELLS = yorkshire.nbells
	val PB_PERM = Perm(yorkshire.firstLeadHead.toString)

	val CALLING_POSITIONS = Set(3,6,7,8)
	val CALLING_POSITION_NAMES = Map(2->"I", 3->"B", 4->"F", 5->"V", 6->"M", 7->"W", 8->"H")
}