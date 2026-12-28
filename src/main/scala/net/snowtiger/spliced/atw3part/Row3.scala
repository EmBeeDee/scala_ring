package net.snowtiger.spliced.atw3part

import net.snowtiger.ringing.{Perm, Row}
import net.snowtiger.spliced.atw3part.Constants._

/**
 * @author mark
 */
case class Row3(three: Set[Row]) {
	def this(row: Row, partEnd: Perm) = this(Set(row, row.permuteBy(partEnd), row.permuteBy(partEnd).permuteBy(partEnd)))
	def is(row: Row) = three(row)
	def isRounds = three.exists(_.isRounds)
	def music = MUSIC.countMusic(three)
	val pick:Row = three.head
	val placeOfTenor = pick.placeOf(8)
	lazy val coursingOrder = three.map(_.coursingOrder(PB_PERM)).toList.sorted.head
	def isCallingPosition(uselessCallingPositions: Set[Row3]) =
		pick.bellAt(1)==1 && CALLING_POSITIONS(placeOfTenor) && !uselessCallingPositions(this)
	lazy val callingPosition = CALLING_POSITION_NAMES(placeOfTenor)
}
