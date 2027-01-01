package net.snowtiger.spliced.atw.probe
import net.snowtiger.spliced.atw._
import net.snowtiger.spliced.search.coursingorder.CoursingOrder
import scala.util.Random
object ExtenderCheck
{
	def main(args: Array[String]): Unit =
	{
		val all = CoursingOrder.positive.toSet
		val rnd = new Random(1)
		var same = 0; var diff = 0
		for (_ <- 0 until 300)
		{
			val start = rnd.shuffle(all.toList.sortBy(_.raw)).head
			var a: NewAtwSetExtender.Method = NewAtwSetExtender.Method.newImpl1(start)
			var b: NewAtwSetExtender.Method = NewAtwSetExtender.Method.newImpl2(start)
			var go = true
			while (go && !a.complete)
			{
				val x = a.availableCOs(all); val y = b.availableCOs(all)
				if (x.map(_.raw)==y.map(_.raw)) same+= 1 else diff+= 1
				val both = x.map(_.raw).intersect(y.map(_.raw)).toList.sorted
				if (both.isEmpty) go = false
				else { val pick = both(rnd.nextInt(both.size)); val co = all.find(_.raw==pick).get; a = a.add(co); b = b.add(co) }
			}
		}
		println("extender: same "+same+" different "+diff)
	}
}
