package net.snowtiger.spliced.atw.probe

import net.snowtiger.spliced.atw._

import scala.collection.mutable
import scala.util.Random

/** Finds sets of mutually true columns, one per position, using compatibility bitsets with smallest-domain-first search. */
class Clique(cands: Array[Array[Column]], nIds: Int = 40320)
{
	val k = cands.length
	val offsets = cands.scanLeft(0)(_+_.length)
	val all: Array[Column] = cands.flatten
	val n = all.length
	val words = (n+63)/64
	val compat = new Array[Array[Long]](n)
	val posOf = new Array[Int](n)
	for (p <- 0 until k; i <- offsets(p) until offsets(p+1)) posOf(i) = p

	{
		val byRow = new Array[Array[Long]](nIds)
		var i = 0
		while (i<n) { val rs = all(i).rows; var j = 0; while (j<rs.length) { var b = byRow(rs(j)); if (b==null) { b = new Array[Long](words); byRow(rs(j)) = b }; b(i>>6) |= 1L<<(i&63); j+= 1 }; i+= 1 }
		i = 0
		while (i<n)
		{
			val bad = new Array[Long](words)
			val rs = all(i).rows
			var j = 0
			while (j<rs.length) { val b = byRow(rs(j)); var w = 0; while (w<words) { bad(w) |= b(w); w+= 1 }; j+= 1 }
			var w = 0
			while (w<words) { bad(w) = ~bad(w); w+= 1 }
			for (q <- offsets(posOf(i)) until offsets(posOf(i)+1)) bad(q>>6) &= ~(1L<<(q&63))
			if ((n&63)!=0) bad(words-1) &= (1L<<(n&63))-1
			compat(i) = bad
			i+= 1
		}
	}

	def count(dom: Array[Long], p: Int): Int =
	{
		val a = offsets(p); val b = offsets(p+1)
		if (a==b) 0
		else
		{
			val wa = a>>6; val wb = (b-1)>>6
			var c = 0; var w = wa
			while (w<=wb)
			{
				var x = dom(w)
				if (w==wa) x &= -1L<<(a&63)
				if (w==wb) { val r = b&63; if (r!=0) x &= (1L<<r)-1 }
				c+= java.lang.Long.bitCount(x); w+= 1
			}
			c
		}
	}

	var nodes = 0L
	var found = 0L
	var truncated = false

	/** Removes columns with no true partner left in some position; repeats until stable. */
	def arcConsistent(dom: Array[Long]): Boolean =
	{
		var changed = true
		while (changed)
		{
			changed = false
			var i = 0
			while (i<n)
			{
				if ((dom(i>>6)&(1L<<(i&63)))!=0)
				{
					val t = new Array[Long](words); var w = 0
					while (w<words) { t(w) = dom(w)&compat(i)(w); w+= 1 }
					var p = 0; var ok = true
					while (ok && p<k) { if (p!=posOf(i) && count(t,p)==0) ok = false; p+= 1 }
					if (!ok) { dom(i>>6) &= ~(1L<<(i&63)); changed = true }
				}
				i+= 1
			}
		}
		(0 until k).forall(count(dom,_)>0)
	}

	def solve(maxNodes: Long, deadline: Long, rnd: Random)(fn: Array[Column]=>Unit): Unit =
	{
		val dom = Array.fill(words)(-1L)
		if ((n&63)!=0) dom(words-1) = (1L<<(n&63))-1
		val sol = new Array[Column](k)
		val done = new Array[Boolean](k)
		def dfs(dom: Array[Long], left: Int): Unit =
		{
			nodes+= 1
			if (left==0) { found+= 1; fn(sol) }
			else if (nodes>maxNodes || ((nodes&1023)==0 && System.currentTimeMillis()>deadline)) truncated = true
			else
			{
				var bp = -1; var bc = Int.MaxValue; var p = 0
				while (p<k && bc>0) { if (!done(p)) { val c = count(dom,p); if (c<bc) { bc = c; bp = p } }; p+= 1 }
				if (bc>0)
				{
					done(bp) = true
					val a = offsets(bp); val len = offsets(bp+1)-a
					val s = if (rnd==null) 0 else rnd.nextInt(len)
					var q = 0
					while (q<len && !truncated)
					{
						val i = a+(q+s)%len
						if ((dom(i>>6)&(1L<<(i&63)))!=0)
						{
							val nd = new Array[Long](words); var w = 0; val cc = compat(i)
							while (w<words) { nd(w) = dom(w)&cc(w); w+= 1 }
							sol(bp) = all(i)
							dfs(nd, left-1)
						}
						q+= 1
					}
					done(bp) = false
				}
			}
		}
		if (arcConsistent(dom)) dfs(dom, k)
	}
}

object Density
{
	def load(): (ColumnTables, Array[Column]) =
	{
		val comp = AtwMethodBuilder.comps.head
		val splices = AtwMethodBuilder.SpliceSpace("l", 1, 'g', Map("a"->4, "b"->6, "c"->2, "d"->2, "e"->2, "f"->6, "g"->1)).splices(comp)
		val newComp = new InputComp(comp, comp.courses.zip(splices).map{(p)=> p._1.preferLength(p._2.size)})
		val tables = ColumnTables.build(newComp, splices)
		val wanted = ColumnTables.byPos(scala.io.Source.fromFile(System.getProperty("seed", "seed.txt")).mkString)
		(tables, Array.tabulate(23)(i=> tables.columns(i).find(c=> c.pns.exists(wanted(tables.names(i)).contains)).get))
	}

	def candidates(tables: ColumnTables, sol: Array[Column], free: Array[Int]) =
	{
		val occ = new Array[Boolean](40320)
		for (i <- 0 until 23; if !free.contains(i); r <- sol(i).rows) occ(r) = true
		free.map(i=> tables.columns(i).filter(c=> { var ok = true; var j = 0; while (ok && j<224) { if (occ(c.rows(j))) ok = false; j+= 1 }; ok }))
	}

	def main(args: Array[String]): Unit =
	{
		val (tables, seed) = load()
		val rnd = new Random(5)
		// chance that two random columns in different positions are true to each other
		val occ = new Array[Boolean](40320)
		var ok = 0; val tries = 400000
		var logSum = 0.0
		for (a <- 0 until 23; b <- a+1 until 23)
		{
			var g = 0; val m = tries/253
			for (_ <- 0 until m)
			{
				val x = tables.columns(a)(rnd.nextInt(tables.columns(a).length)); val y = tables.columns(b)(rnd.nextInt(tables.columns(b).length))
				for (r <- x.rows) occ(r) = true
				if (!y.rows.exists(occ(_))) g+= 1
				for (r <- x.rows) occ(r) = false
			}
			ok+= g; logSum+= math.log10(math.max(g, 0.5)/m)
		}
		println("pair truth "+ok.toDouble/(tries/253*253)+"; log10 of naive expected solutions "+(tables.columns.map(c=> math.log10(c.length)).sum+logSum))
		val deadline = System.currentTimeMillis()+System.getProperty("secs","60").toInt*1000L
		for (k <- 10 to 22)
		{
			val stop = System.currentTimeMillis()+7000
			var rounds = 0; var founds = 0L; var trunc = 0; var nodes = 0L; var csize = 0L; var setup = 0L
			while (System.currentTimeMillis()<stop && System.currentTimeMillis()<deadline+30000)
			{
				val free = rnd.shuffle((0 until 23).toList).take(k).toArray
				val c = candidates(tables, seed, free)
				csize+= c.map(_.length).sum
				if (c.map(_.length).sum<60000)
				{
					val t = System.nanoTime()
					val q = new Clique(c)
					setup+= System.nanoTime()-t
					q.solve(Long.MaxValue, System.currentTimeMillis()+4000, null)(_=> ())
					founds+= q.found; nodes+= q.nodes; if (q.truncated) trunc+= 1
				}
				rounds+= 1
			}
			println("free %d: rounds %d, cut short %d, columns left %d, completions/round %.1f, nodes/round %d, setup ms %.1f".format(k, rounds, trunc, csize/rounds, founds.toDouble/rounds, nodes/rounds, setup/1e6/rounds))
		}
	}
}
