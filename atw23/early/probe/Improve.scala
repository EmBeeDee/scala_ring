package net.snowtiger.spliced.atw.probe

import scala.util.Random

/** Large-neighbourhood annealing: free a dozen or more methods, enumerate every completion, move to a good one. */
object Improve
{
	def main(args: Array[String]): Unit =
	{
		val (tables, seed) = Density.load()
		println("\nseed "+Neighbourhood.score(seed, (0.1,1,1)))
		val secs = System.getProperty("secs","50").toInt
		val threads = System.getProperty("threads","4").toInt
		val temp = System.getProperty("temp","2").toDouble
		val maxStart = System.getProperty("maxStart","6").toInt
		for ((name,w) <- List("balanced"->(0.1,1.0,1.0), "composition music"->(0.01,1.0,1.0), "5678s"->(0.01,0.5,3.0), "method music"->(1.0,0.5,0.5)))
			run(name, w, secs, threads, temp, maxStart, tables, seed)
	}

	def varied(sol: Array[Column], lhgs: Vector[String], maxStart: Int) =
		sol.groupBy(_.start).values.forall(_.length<=maxStart) && sol.map(c=> lhgs(c.pos)+c.above).distinct.length==23

	def run(name: String, w: (Double,Double,Double), secs: Int, threads: Int, temp: Double, maxStart: Int, tables: ColumnTables, seed: Array[Column]): Unit =
	{
		println("=== "+name)
		val t0 = System.currentTimeMillis()
		val end = t0+secs*1000L
		val lock = new Object
		var best = seed; var bestV = Neighbourhood.score(seed,w)._1
		val rounds = new java.util.concurrent.atomic.AtomicLong; val seen = new java.util.concurrent.atomic.AtomicLong
		def work(t: Int): Unit =
		{
			val rnd = new Random(t*104729L+17)
			var cur = seed; var curV = Neighbourhood.score(seed,w)._1
			while (System.currentTimeMillis()<end)
			{
				val k = 12+rnd.nextInt(6)
				val free = rnd.shuffle((0 until 23).toList).take(k).toArray
				val c = Density.candidates(tables, cur, free)
				if (c.map(_.length).sum<12000)
				{
					val q = new Clique(c)
					val fixed = (0 until 23).filter(i=> !free.contains(i)).map(cur(_)).toArray
					val ft = Array.tabulate(23)(r=> fixed.map(_.total(r).toInt).sum); val f5 = Array.tabulate(23)(r=> fixed.map(_.r5678(r).toInt).sum); val fm = fixed.map(_.methodMusic).sum
					var bv = Double.NegativeInfinity; var bs: Array[Column] = null
					q.solve(3000000, math.min(end, System.currentTimeMillis()+2500), rnd)
					{ part=>
						var m = fm; var i = 0
						while (i<k) { m+= part(i).methodMusic; i+= 1 }
						var r = 0; var top = 0.0
						while (r<23)
						{
							var a = ft(r); var b = f5(r); i = 0
							while (i<k) { val x = part(i); a+= x.total(r); b+= x.r5678(r); i+= 1 }
							val v = w._2*a+w._3*b
							if (v>top) top = v
							r+= 1
						}
						val v = w._1*m+top-temp*math.log(rnd.nextDouble()+1e-12)*(1-(System.currentTimeMillis()-t0).toDouble/(secs*1000))
						if (v>bv)
						{
							val sol = cur.clone; for (x <- part) sol(x.pos) = x
							if (varied(sol, tables.lhgs, maxStart)) { bv = v; bs = sol }
						}
					}
					rounds.incrementAndGet(); seen.addAndGet(q.found)
					if (bs!=null)
					{
						cur = bs; curV = Neighbourhood.score(bs,w)._1
						lock.synchronized { if (curV>bestV) { bestV = curV; best = bs; println("%5.1fs %.1f %s changed %d".format((System.currentTimeMillis()-t0)/1000.0, curV, Neighbourhood.score(bs,w)._2, bs.zip(seed).count(p=> p._1 ne p._2))) } }
					}
				}
			}
		}
		val ts = (0 until threads).map(t=> new Thread(()=> work(t)))
		ts.foreach(_.start()); ts.foreach(_.join())
		println("rounds "+rounds+" completions seen "+seen)
		println("starts "+best.map(_.start).groupBy(identity).view.mapValues(_.length).toList.sortBy(-_._2).mkString(" "))
		println("RESULT "+name+": SOLUTION: "+Neighbourhood.score(best,w)._2+": "+best.map(c=> "C"+tables.names(c.pos)+"/"+c.pns.mkString(",")+" ("+c.methodMusic+")").mkString(" "))
	}
}
