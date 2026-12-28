package net.snowtiger.ringing

/**
 * @author mark
 */

trait Music
{
	def name: String

	def countMusic(row: Row): Int

	def countMusic(rows: Iterable[Row]): Int = rows.map(countMusic).sum

	protected def scoreMatch(row: Row, toMatch: Row): Int = scoreIfTrue(row==toMatch)

	protected def scoreIfTrue(bool: Boolean) = if (bool) 1 else 0

	protected def isSucceedingBell(row: Row, placeOfSmaller: Int, placeOfBigger: Int) =
		row.bellAt(placeOfSmaller)+1 == row.bellAt(placeOfBigger)

	protected def ascendingRun(row: Row, from: Int, to: Int): Boolean =
	{
		to<=from || isSucceedingBell(row, from, from+1) && ascendingRun(row, from+1, to)
	}

	protected def descendingRun(row: Row, from: Int, to: Int): Boolean =
	{
		to<=from || isSucceedingBell(row, from+1, from) && descendingRun(row, from+1, to)
	}
}

trait UnnamedMusic extends Music {
	override def name: String = ""
}

class CompositeMusic(music: Music*) extends Music
{
	def countMusic(row: Row) = music.map(_.countMusic(row)).sum
	override def name: String = "music"
}