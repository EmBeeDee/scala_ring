package net.snowtiger.spliced.atw.probe

import java.util.concurrent.atomic.AtomicReference

import net.snowtiger.ringing.PN
import net.snowtiger.spliced.atw._
import net.snowtiger.spliced.atw.construct._

import scala.collection.mutable
import scala.collection.mutable.ArrayBuffer
import scala.util.Random

/** One finished method column: its rows as global ids, with additive music figures for all 23 rotations. */
class Column(val pos: Int, val rows: Array[Int], val methodMusic: Int, val total: Array[Short], val r5678: Array[Short], val queens: Array[Boolean], val pns: List[String], val start: String, val above: String)

class ColumnTables(val names: Vector[String], val lhgs: Vector[String], val columns: Vector[Array[Column]])

object ColumnTables
{
	def build(comp: InputComp, splices: List[List[String]]): ColumnTables =
	{
		val cos = comp.getCompCOs
		build(splices.zipWithIndex.flatMap(p=> AtwMethodBuilder.buildMethodLeads(p._2, cos(p._2), p._1)))
	}

	def build(methodLeads: List[MethodLeads]): ColumnTables =
	{
		AtwMethodBuilder.buildCompMusicForRows(methodLeads)
		val stalagmites = new StalagmiteBuilder(methodLeads).stalagmites
		val stalactites = new StalactiteBuilder(methodLeads, stalagmites).stalactites
		val cache = new java.util.IdentityHashMap[RowArray,Array[Int]]()
		def ids(ra: RowArray) =
		{
			var a = cache.get(ra)
			if (a==null)
			{
				val nums = RowBitSet.numberedRows(ra.treblePos)
				a = ra.toRows.map(r=> (ra.treblePos-1)*5040+nums(r))
				cache.put(ra, a)
			}
			a
		}
		val cols = stalactites.zipWithIndex.map{(p)=>
			val buf = ArrayBuffer[Column]()
			p._1.visitFinishes(Nil, (rev, f)=> {
				val rows = rev.reverse.flatMap(x=> ids(x._1)).toArray
				val rot = f.totalCompMusic.perRotation
				val m = f.getFinishMethods.toList
				buf+= new Column(p._2, rows, f.methodMusic, rot.map(_.total.toShort).toArray, rot.map(_.r5678.toShort).toArray, rot.map(_.queens).toArray,
					m.map(PN.output(_)), PN.output(m.head.take(2)), m.map(x=> PN.output(x.take(10).zip(SectionTables.TreblePath).map(q=> q._1.placesAbove(q._2)))).min)
			})
			buf.toArray
		}
		new ColumnTables(stalactites.map(_.course.pos), stalactites.map(_.course.lhGroup), cols)
	}

	def byPos(solution: String) = """C(\d\.\d)/(\S+) \(\d+\)""".r.findAllMatchIn(solution).map(m=> m.group(1)->m.group(2).split(',').toList).toMap
}

case class Score(method: Int, total: Int, r5678: Int, rot: Int, queens: Boolean)
{
	override def toString = method+" ("+total+"/"+r5678+(if (queens) "Q" else "")+", rot "+rot+")"
}

object Neighbourhood
{
	def score(sol: Array[Column], w: (Double,Double,Double)): (Double, Score) =
	{
		val m = sol.map(_.methodMusic).sum
		var best = (Double.NegativeInfinity, null: Score)
		for (r <- 0 until 23)
		{
			var t = 0; var f = 0; var q = false
			for (c <- sol) { t+= c.total(r); f+= c.r5678(r); q|= c.queens(r) }
			val v = w._1*m + w._2*t + w._3*f
			if (v>best._1) best = (v, Score(m, t, f, r, q))
		}
		best
	}

	def main(args: Array[String]): Unit =
	{
		val seconds = System.getProperty("secs", "120").toInt
		val threads = System.getProperty("threads", "3").toInt
		val w = System.getProperty("w", "0.1,1,1").split(',').map(_.toDouble) match { case Array(a,b,c) => (a,b,c) }
		val maxStart = System.getProperty("maxStart", "6").toInt
		val seedSol = scala.io.Source.fromFile(System.getProperty("seed", "seed.txt")).mkString
		val comp = AtwMethodBuilder.comps.head
		val splices = AtwMethodBuilder.SpliceSpace("l", 1, 'g', Map("a"->4, "b"->6, "c"->2, "d"->2, "e"->2, "f"->6, "g"->1)).splices(comp)
		val newComp = new InputComp(comp, comp.courses.zip(splices).map{(p)=> p._1.preferLength(p._2.size)})
		val tables = ColumnTables.build(newComp, splices)
		println("\nColumns: "+tables.names.zip(tables.columns.map(_.length)).mkString(" "))
		val wanted = ColumnTables.byPos(seedSol)
		val start: Array[Column] = Array.tabulate(23){i=>
			tables.columns(i).find(c=> c.pns.exists(wanted(tables.names(i)).contains)).getOrElse{ println("NOT IN TABLES "+tables.names(i)+" "+wanted(tables.names(i))); null } }
		if (start.contains(null)) return
		val occ = new Array[Boolean](40320)
		println("seed false rows "+start.flatMap(_.rows).count(r=> { val was = occ(r); occ(r) = true; was }))
		println("seed score "+score(start, w)+" starts "+start.map(_.start).groupBy(identity).view.mapValues(_.length).toList.sortBy(-_._2).mkString(" "))
		val global = new AtomicReference[(Double,Array[Column])]((score(start,w)._1, start))
		val t0 = System.currentTimeMillis()
		val totals = Array.fill(threads)(0L)
		val sizes = Array.fill(threads)(mutable.Map[Int,(Long,Long)]())
		def report(v: Double, sol: Array[Column]): Unit = global.synchronized {
			if (v>global.get._1+1e-9)
			{
				global.set((v, sol.clone))
				println("%6.1fs BEST %.1f %s changed %d".format((System.currentTimeMillis()-t0)/1000.0, v, score(sol,w)._2, sol.zip(start).count(p=> p._1 ne p._2)))
			}
		}
		def run(t: Int): Unit =
		{
			val rnd = new Random(t*7919+1)
			var cur = start.clone
			var curV = score(cur, w)._1
			val occupied = new Array[Boolean](40320)
			while (System.currentTimeMillis()-t0<seconds*1000L)
			{
				if (rnd.nextInt(200)==0) { cur = global.get._2.clone; curV = global.get._1 }
				val k = 4+rnd.nextInt(6)
				val free = rnd.shuffle((0 until 23).toList).take(k).toArray
				java.util.Arrays.fill(occupied, false)
				for (i <- 0 until 23; if !free.contains(i); r <- cur(i).rows) occupied(r) = true
				val cands = free.map(i=> tables.columns(i).filter(c=> { var ok = true; var j = 0; while (ok && j<224) { if (occupied(c.rows(j))) ok = false; j+= 1 }; ok }))
				val order = cands.indices.sortBy(i=> cands(i).length).toArray
				var nodes = 0
				var found = 0L
				val sol = cur.clone
				var best: Array[Column] = null
				var bestV = Double.NegativeInfinity
				def dfs(d: Int): Unit =
				{
					if (d==k)
					{
						found+= 1
						val v = score(sol, w)._1
						if (v>bestV || (v==bestV && rnd.nextBoolean()))
						{
							val starts = sol.groupBy(_.start).values.map(_.length).max
							val aboves = sol.map(c=> tables.lhgs(c.pos)+c.above).distinct.length
							if (starts<=maxStart && aboves==23) { bestV = v; best = sol.clone }
						}
					}
					else
					{
						val cs = cands(order(d))
						val i0 = if (cs.length>0) rnd.nextInt(cs.length) else 0
						var n = 0
						while (n<cs.length && nodes<200000)
						{
							val c = cs((n+i0)%cs.length)
							var ok = true; var j = 0
							while (ok && j<224) { if (occupied(c.rows(j))) ok = false; j+= 1 }
							nodes+= 1
							if (ok)
							{
								for (r <- c.rows) occupied(r) = true
								sol(free(order(d))) = c
								dfs(d+1)
								for (r <- c.rows) occupied(r) = false
							}
							n+= 1
						}
					}
				}
				dfs(0)
				totals(t)+= 1
				val s = sizes(t).getOrElse(k, (0L,0L)); sizes(t)(k) = (s._1+1, s._2+found)
				if (best!=null && (bestV>=curV-1.5*rnd.nextDouble()*(if (rnd.nextInt(4)==0) 1 else 0)))
				{
					cur = best; curV = bestV
					report(curV, cur)
				}
			}
		}
		val ts = (0 until threads).map(t=> new Thread(()=> run(t)))
		ts.foreach(_.start()); ts.foreach(_.join())
		println("rounds "+totals.sum)
		for (k <- 4 to 9) { val xs = sizes.flatMap(_.get(k)); println("free "+k+": rounds "+xs.map(_._1).sum+", completions/round "+xs.map(_._2).sum.toDouble/xs.map(_._1).sum) }
		val (v, sol) = global.get
		println("FINAL "+score(sol, w)+" starts "+sol.map(_.start).groupBy(identity).view.mapValues(_.length).toList.sortBy(-_._2).mkString(" "))
		println("*** SOLUTION: "+score(sol,w)._2+": "+sol.map(c=> "C"+tables.names(c.pos)+"/"+c.pns.mkString(",")+" ("+c.methodMusic+")").mkString(" "))
	}
}
