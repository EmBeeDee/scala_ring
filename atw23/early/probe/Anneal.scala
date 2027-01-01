package net.snowtiger.spliced.atw.probe

import java.util.SplittableRandom
import java.util.concurrent.atomic.AtomicLong

/** Keeps all 23 methods in place, false or not, and anneals clashes (false rows and repeated blue lines) against music. */
object Anneal
{
	def main(args: Array[String]): Unit =
	{
		def prop(k: String, d: String) = System.getProperty(k, d)
		val t = Plans.tables(prop("plan","l1"))
		val n = t.columns.length
		val secs = prop("secs","60").toInt; val threads = prop("threads","4").toInt; val moves = (prop("moves","30").toDouble*1e6).toLong
		val hots = prop("hot","6").split(';').map(_.toDouble); val colds = prop("cold","0.6").split(';').map(_.toDouble); val mws = prop("mw","0.2").split(';').map(_.toDouble); val fix = prop("fix","10").toInt; val clash = prop("clash","1").toDouble
		val w = prop("w","0.1,1,1").split(',').map(_.toDouble) match { case Array(a,b,c) => (a,b,c) }
		val rots = prop("rots","16,7").split(',').map(_.toInt)
		val maxStart = prop("maxStart","6").toInt
		val lineIds = t.columns.iterator.flatMap(_.iterator).map(_.rows.max).max+1
		val aboveIds = scala.collection.mutable.HashMap[String,Int]()
		val startIds = scala.collection.mutable.HashMap[String,Int]()
		// Rows are packed as 16-bit ids in a shuffled order, so that a hopeless method is found out within its first few
		val order = new scala.util.Random(1).shuffle((0 until 224).toList).toArray
		val rowIds = t.columns.map{cs=> val a = new Array[Char](cs.length*224); for (i <- cs.indices; k <- 0 until 224) a(i*224+k) = cs(i).rows(order(k)).toChar; a }.toArray
		// Seven blue lines, then the work above the treble, which may not be repeated within a lead head group
		val lineRefs = t.columns.map{cs=> val a = new Array[Int](cs.length*8); for (i <- cs.indices) { for (k <- 0 until 7) a(i*8+k) = cs(i).rows(224+k); a(i*8+7) = lineIds+aboveIds.getOrElseUpdate(t.lhgs(cs(i).pos)+cs(i).above, aboveIds.size) }; a }.toArray
		val starts = t.columns.map(_.map(c=> startIds.getOrElseUpdate(c.start, startIds.size))).toArray
		val nIds = lineIds+aboveIds.size
		val movable = (0 until n).filter(i=> t.columns(i).length>1).toArray
		val done = new AtomicLong; val runs = new AtomicLong; val valid = new AtomicLong
		val lock = new Object
		var pareto = List[(Score,Array[Column])]()
		val t0 = System.currentTimeMillis(); val end = t0+secs*1000L
		val lows = new java.util.concurrent.ConcurrentLinkedQueue[Int]()
		println("=== anneal plan "+prop("plan","l1")+" weights "+w+" moves "+moves+" temperature "+hots.mkString(";")+" to "+colds.mkString(";")+" music "+mws.mkString(";"))

		def record(s: Array[Column]): Unit = lock.synchronized {
			val z = Neighbourhood.score(s, w)._2
			def beats(a: Score, b: Score) = a.method>=b.method && a.total>=b.total && a.r5678>=b.r5678
			if (!pareto.exists(p=> beats(p._1, z)))
			{
				pareto = (z,s)::pareto.filterNot(p=> beats(z, p._1))
				println("%6.1fs FULL %s".format((System.currentTimeMillis()-t0)/1000.0, z))
			}
		}

		def work(th: Int): Unit =
		{
			val rnd = new SplittableRandom(prop("rs","1").toLong*1000+th)
			val own = new Array[Int](nIds)
			val hot = hots(th%hots.length); val cold = colds(th%colds.length); val mw = mws(th%mws.length)
			while (System.currentTimeMillis()<end)
			{
				val r = rots(((runs.getAndIncrement())%rots.length).toInt)
				java.util.Arrays.fill(own, 0)
				val nStart = new Array[Int](startIds.size)
				val music = t.columns.map(_.map(c=> mw*(w._1*c.methodMusic+w._2*c.total(r)+w._3*c.r5678(r)))).toArray
				val cur = Array.tabulate(n)(i=> rnd.nextInt(t.columns(i).length))
				def put(i: Int, c: Int, d: Int): Unit =
				{
					val a = rowIds(i); var j = c*224; val e = j+224; while (j<e) { own(a(j))^= 1<<i; j+= 1 }
					val l = lineRefs(i); j = c*8; val f = j+8; while (j<f) { own(l(j))^= 1<<i; j+= 1 }
					nStart(starts(i)(c))+= d
				}
				def clashes(i: Int, c: Int): Int = clashesUpTo(i, c, 1e9)
				/** Rows shared with the other methods, whichever method is now in this position. */
				def clashesUpTo(i: Int, c: Int, limit: Double): Int =
				{
					var k = if (nStart(starts(i)(c))-(if (starts(i)(cur(i))==starts(i)(c)) 1 else 0)>=maxStart) 4 else 0
					val a = rowIds(i); var j = c*224; val e = j+224; val others = ~(1<<i)
					while (j<e && k<=limit)
					{
						k+= Integer.bitCount(own(a(j))&others)+Integer.bitCount(own(a(j+1))&others)+Integer.bitCount(own(a(j+2))&others)+Integer.bitCount(own(a(j+3))&others)
						j+= 4
					}
					if (k<=limit) { val l = lineRefs(i); j = c*8; val f = j+8; while (j<f) { k+= Integer.bitCount(own(l(j))&others); j+= 1 } }
					k
				}
				val known = new Array[Int](n); java.util.Arrays.fill(known, -1)
				for (i <- 0 until n) put(i, cur(i), 1)
				var low = Int.MaxValue; var m = 0L; var temp = hot; var recorded = Double.NegativeInfinity
				var total = -1
				var phase = 0
				var phaseStart = 0L; var phaseMoves = moves; var top = hot
				val reheats = prop("reheats","6").toInt; val reheat = prop("reheat","0.7").toDouble
				var lastTrace = 0
				while (m<phaseStart+phaseMoves)
				{
					if ((m&16383)==0)
					{
						temp = top*math.pow(cold/top, (m-phaseStart).toDouble/phaseMoves)
						if (System.currentTimeMillis()>end) { m = phaseStart+phaseMoves; phase = 1000 }
						total = 0; for (i <- 0 until n) total+= clashes(i, cur(i))
						val tr = (20*(m-phaseStart)/phaseMoves).toInt
						if (th==0 && phase==0 && tr!=lastTrace) { lastTrace = tr; println("trace temp %.3f clashes %d %s".format(temp, total/2, Neighbourhood.score(Array.tabulate(n)(x=> t.columns(x)(cur(x))), w)._2)) }
					}
					val i = movable(rnd.nextInt(movable.length)); val size = t.columns(i).length
					val c = if ((rnd.nextInt()&1)==0) rnd.nextInt(size) else { val span = 1<<(1+rnd.nextInt(9)); math.floorMod(cur(i)+rnd.nextInt(2*span+1)-span, size) }
					if (c!=cur(i))
					{
						val old = cur(i)
						if (known(i)<0) known(i) = clashes(i, old)
						val k0 = known(i)
						// Draw the most clashes this move could be accepted with first, so that counting can stop as soon as it is passed
						val limit = k0+(music(i)(c)-music(i)(old)-temp*math.log(1-rnd.nextDouble()))/clash
						val k1 = if (limit<0) 1000 else clashesUpTo(i, c, limit)
						if (k1<=limit)
						{
							put(i, old, -1); cur(i) = c; put(i, c, 1); java.util.Arrays.fill(known, -1); total+= 2*(k1-k0)
							if (total<low) low = total
							if (total==0)
							{
								val v = (0 until n).map(x=> music(x)(cur(x))).sum
								if (v>recorded) { recorded = v; valid.incrementAndGet(); record(Array.tabulate(n)(x=> t.columns(x)(cur(x)))) }
							}
						}
					}
					m+= 1
					if (m==phaseStart+phaseMoves && phase<reheats)
					{
						println("%6.1fs phase %d cold %.2f music %.2f: clashes %d, %s, best full %.1f".format((System.currentTimeMillis()-t0)/1000.0, phase, cold, mw, total/2, Neighbourhood.score(Array.tabulate(n)(x=> t.columns(x)(cur(x))), w)._2, recorded/mw))
						phase+= 1; phaseStart = m; phaseMoves = moves/5; top = reheat
					}
				}
				done.addAndGet(m); lows.add(low)
				if (fix>0 && recorded==Double.NegativeInfinity && System.currentTimeMillis()<end)
				{
					// Take out the methods which clash most until the rest are true together, then fill the gaps exactly
					val here = Array.tabulate(n)(x=> t.columns(x)(cur(x)))
					val holes = scala.collection.mutable.Set[Int]()
					var worst = 1
					while (worst>0)
					{
						val k = (0 until n).filterNot(holes.contains).map{x=> put(x, cur(x), -1); val z = clashes(x, cur(x)); put(x, cur(x), 1); (z,x)}
						worst = k.map(_._1).max
						if (worst>0) { val x = k.maxBy(p=> (p._1, movable.contains(p._2)))._2; holes+= x; put(x, cur(x), -1) }
					}
					val before = Neighbourhood.score(here, w)._2
					if (holes.size<=8)
					{
						for (x <- holes) here(x) = new Column(x, Array(), 0, new Array[Short](23), new Array[Short](23), new Array[Boolean](23), List("-"), "?"+x, "?"+x)
						var got = 0
						val eng = new Engine(t, w, math.min(fix, ((end-System.currentTimeMillis())/1000).toInt+1), 1, 3, maxStart, Some(here), rnd.nextInt(1000000), true, s=> { got+= 1; record(s) })
						eng.run()
						println("%6.1fs run hot %.1f cold %.2f music %.2f: clashes %d, before %s, took out %d, filled %d, best %s".format((System.currentTimeMillis()-t0)/1000.0, hot, cold, mw, low/2, before, holes.size, got, if (got>0) "rounds "+eng.rounds+" first %.1fs ".format(eng.firstFull)+ Neighbourhood.score(eng.best, w)._2.toString else "-"))
					}
					else println("%6.1fs run hot %.1f cold %.2f music %.2f: clashes %d, too many to take out: %d".format((System.currentTimeMillis()-t0)/1000.0, hot, cold, mw, low/2, holes.size))
				}
			}
		}
		val ts = (0 until threads).map(x=> new Thread(()=> work(x)))
		ts.foreach(_.start()); ts.foreach(_.join())
		println("moves a second for each thread %.2fM".format(done.get/1e6/threads/secs)); println("runs "+runs+" moves "+done.get/1000000+"M valid "+valid+" lowest clashes "+lows.toArray.toList.map(_.toString.toInt/2).sorted.take(20).mkString(" "))
		for (p <- pareto.sortBy(-_._1.total)) println("PARETO SOLUTION: "+p._1+": "+p._2.map(c=> "C"+t.names(c.pos)+"/"+c.pns.mkString(",")+" ("+c.methodMusic+")").mkString(" "))
	}
}
