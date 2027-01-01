package net.snowtiger.spliced.atw.probe

import java.io._
import scala.util.Random

object TableCache
{
	def load(file: String): (ColumnTables, Array[Column]) =
	{
		val f = new File(file)
		if (!f.exists)
		{
			val (t, _) = Density.load()
			val o = new DataOutputStream(new BufferedOutputStream(new FileOutputStream(f), 1<<20))
			o.writeInt(t.names.length); t.names.foreach(o.writeUTF); t.lhgs.foreach(o.writeUTF)
			for (cs <- t.columns)
			{
				o.writeInt(cs.length)
				for (c <- cs) { o.writeInt(c.pos); c.rows.foreach(r=> o.writeShort(r)); o.writeInt(c.methodMusic); c.total.foreach(x=> o.writeShort(x)); c.r5678.foreach(x=> o.writeShort(x)); c.queens.foreach(o.writeBoolean); o.writeInt(c.pns.length); c.pns.foreach(o.writeUTF); o.writeUTF(c.start); o.writeUTF(c.above) }
			}
			o.close()
		}
		val i = new DataInputStream(new BufferedInputStream(new FileInputStream(f), 1<<20))
		val n = i.readInt; val names = Vector.fill(n)(i.readUTF); val lhgs = Vector.fill(n)(i.readUTF)
		val cols = Vector.fill(n){ val m = i.readInt; Array.fill(m){ new Column(i.readInt, Array.fill(224)(i.readShort&0xffff), i.readInt, Array.fill(23)(i.readShort), Array.fill(23)(i.readShort), Array.fill(23)(i.readBoolean), List.fill(i.readInt)(i.readUTF), i.readUTF.intern, i.readUTF.intern) } }
		i.close()
		val t = new ColumnTables(names, lhgs, cols)
		(t, find(t, scala.io.Source.fromFile(System.getProperty("seed", "seed.txt")).mkString))
	}

	def find(t: ColumnTables, s: String) =
	{
		val wanted = ColumnTables.byPos(s)
		Array.tabulate(23)(i=> t.columns(i).find(c=> c.pns.exists(wanted(t.names(i)).contains)).get)
	}
}

/** Best-first exact search: columns are sorted by weight for one rotation, so the first live bit bounds each position. */
class Bounded(cands: Array[Array[Column]], weight: Column=>Double, nIds: Int = 40320) extends Clique(cands.map(_.sortBy(c=> -weight(c))), nIds)
{
	val wt = all.map(weight)

	private def first(dom: Array[Long], p: Int): Int =
	{
		val a = offsets(p); val b = offsets(p+1)
		var w = a>>6; val wb = (b-1)>>6
		while (w<=wb)
		{
			var x = dom(w)
			if (w==(a>>6)) x &= -1L<<(a&63)
			if (x!=0) { val i = (w<<6)+java.lang.Long.numberOfTrailingZeros(x); return if (i<b) i else -1 }
			w+= 1
		}
		-1
	}

	/** Calls fn for every solution beating the threshold; fn returns the new threshold. */
	def maximise(threshold0: Double, deadline: Long)(fn: (Array[Column],Double)=>Double): Unit =
	{
		var threshold = threshold0
		val dom = Array.fill(words)(-1L); if ((n&63)!=0) dom(words-1) = (1L<<(n&63))-1
		val sol = new Array[Column](k); val done = new Array[Boolean](k)
		def dfs(dom: Array[Long], left: Int, sum: Double): Unit =
		{
			nodes+= 1
			if ((nodes&255)==0 && System.currentTimeMillis()>deadline) truncated = true
			if (left==0) { found+= 1; threshold = fn(sol, sum) }
			else if (!truncated)
			{
				var ub = sum; var p = 0; var dead = false
				while (p<k && !dead) { if (!done(p)) { val f = first(dom,p); if (f<0) dead = true else ub+= wt(f) }; p+= 1 }
				if (!dead && ub>threshold)
				{
					var bp = -1; var bc = Int.MaxValue; p = 0
					while (p<k) { if (!done(p)) { val c = count(dom,p); if (c<bc) { bc = c; bp = p } }; p+= 1 }
					val slack = ub-wt(first(dom,bp))
					done(bp) = true
					var i = offsets(bp); val e = offsets(bp+1)
					while (i<e && !truncated)
					{
						if ((dom(i>>6)&(1L<<(i&63)))!=0)
						{
							if (slack+wt(i)<=threshold) i = e
							else
							{
								val nd = new Array[Long](words); var w = 0; val cc = compat(i)
								while (w<words) { nd(w) = dom(w)&cc(w); w+= 1 }
								sol(bp) = all(i)
								dfs(nd, left-1, sum+wt(i))
							}
						}
						i+= 1
					}
					done(bp) = false
				}
			}
		}
		if (cands.forall(_.length>0)) dfs(dom, k, 0)
	}
}

object BoundedImprove
{
	def main(args: Array[String]): Unit =
	{
		val t00 = System.currentTimeMillis()
		val (tables, seed) = TableCache.load("tables.bin")
		println("loaded in "+(System.currentTimeMillis()-t00)/1000.0+"s, seed "+Neighbourhood.score(seed,(0.1,1,1)))
		val secs = System.getProperty("secs","60").toInt; val threads = System.getProperty("threads","4").toInt
		val maxStart = System.getProperty("maxStart","6").toInt; val temp = System.getProperty("temp","4").toDouble
		val kmin = System.getProperty("kmin","13").toInt; val kmax = System.getProperty("kmax","18").toInt
		val w = System.getProperty("w", "0.02,1,1").split(',').map(_.toDouble) match { case Array(a,b,c) => (a,b,c) }
		// loose upper bound: best column in every position, ignoring truth
		println("bound ignoring truth (best rotation) "+(0 until 23).map(r=> tables.columns.map(_.map(c=> w._1*c.methodMusic+w._2*c.total(r)+w._3*c.r5678(r)).max).sum).max)
		val t0 = System.currentTimeMillis(); val end = t0+secs*1000L
		val lock = new Object; var best = seed; var bestV = Neighbourhood.score(seed,w)._1
		println("start value "+bestV)
		val stats = new java.util.concurrent.ConcurrentHashMap[Int,Array[Long]]()
		def work(t: Int): Unit =
		{
			val rnd = new Random(t*104729L+System.getProperty("rs","1").toInt)
			var cur = seed; var curV = bestV
			while (System.currentTimeMillis()<end)
			{
				val frac = (System.currentTimeMillis()-t0).toDouble/(secs*1000)
				if (rnd.nextInt(60)==0) { lock.synchronized { cur = best; curV = bestV } }
				val k = kmin+rnd.nextInt(kmax-kmin+1)
				val free = rnd.shuffle((0 until 23).toList).take(k).toArray
				val s = Neighbourhood.score(cur,w)._2
				val r = if (rnd.nextInt(5)==0) rnd.nextInt(23) else s.rot
				def wt(c: Column) = w._1*c.methodMusic+w._2*c.total(r)+w._3*c.r5678(r)
				val target = curV+temp*(1-frac)*math.log(rnd.nextDouble()+1e-9)*0.7
				val keep = (0 until 23).filter(i=> !free.contains(i)).map(i=> wt(cur(i))).sum
				val c0 = Density.candidates(tables, cur, free)
				// drop columns that cannot reach the target even with the best column everywhere else
				var c = c0; var go = true
				val mx = c.map(x=> if (x.isEmpty) -1e9 else x.map(wt).max); val tot = mx.sum+keep
				c = c.zip(mx).map(p=> p._1.filter(x=> tot-p._2+wt(x)>target))
				val n = c.map(_.length).sum
				if (c.forall(_.length>0) && n<9000)
				{
					val q = new Bounded(c, wt)
					var bs: Array[Column] = null; var bv = 0.0
					q.maximise(target-keep, math.min(end, System.currentTimeMillis()+4000))
					{ (part,sum)=>
						val sol = cur.clone; for (x <- part) sol(x.pos) = x
						if ((0 until 23).exists(i=> sol(i) ne cur(i)) && Improve.varied(sol, tables.lhgs, maxStart)) { bs = sol; bv = sum; sum }
						else if (bs==null) target-keep else bv
					}
					val st = stats.computeIfAbsent(k, _=> new Array[Long](4))
					st.synchronized { st(0)+= 1; if (q.truncated) st(1)+= 1; st(2)+= q.nodes; if (bs!=null) st(3)+= 1 }
					if (bs!=null)
					{
						cur = bs; val z = Neighbourhood.score(bs,w); curV = z._1
						lock.synchronized { if (curV>bestV+1e-9) { bestV = curV; best = bs; println("%5.1fs %.2f %s changed %d".format((System.currentTimeMillis()-t0)/1000.0, curV, z._2, bs.zip(seed).count(p=> p._1 ne p._2))) } }
					}
				}
			}
		}
		val ts = (0 until threads).map(t=> new Thread(()=> work(t)))
		ts.foreach(_.start()); ts.foreach(_.join())
		stats.forEach((k,v)=> println("free "+k+" rounds "+v(0)+" cut short "+v(1)+" nodes/round "+v(2)/v(0)+" moved "+v(3)))
		println("starts "+best.map(_.start).groupBy(identity).view.mapValues(_.length).toList.sortBy(-_._2).mkString(" "))
		println("RESULT SOLUTION: "+Neighbourhood.score(best,w)._2+": "+best.map(c=> "C"+tables.names(c.pos)+"/"+c.pns.mkString(",")+" ("+c.methodMusic+")").mkString(" "))
	}
}
