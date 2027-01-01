package net.snowtiger.spliced.atw.probe

import java.io._
import java.util.concurrent.atomic.AtomicLong

import net.snowtiger.spliced.atw._
import net.snowtiger.spliced.search

import scala.collection.mutable
import scala.util.Random

/** A plan is the splice of lead head groups on the four course sets. */
object Plans
{
	val Spaces = List(
		("l", 'g', Map("a"->4, "b"->6, "c"->2, "d"->2, "e"->2, "f"->6, "g"->1)),
		("m", 'j', Map("a"->3, "b"->6, "c"->2, "d"->2, "e"->2, "f"->7, "j"->1)),
		("n", 'l', Map("a"->4, "b"->6, "c"->1, "d"->2, "e"->2, "f"->7, "l"->1)),
		("p", 'k', Map("a"->4, "b"->7, "c"->2, "d"->2, "e"->1, "f"->6, "k"->1)),
		("q", 'h', Map("a"->5, "b"->5, "c"->2, "d"->2, "e"->2, "f"->6, "h"->1)),
		("r", 'k', Map("a"->4, "b"->5, "c"->2, "d"->2, "e"->2, "f"->7, "k"->1)))

	def splices(plan: String): List[List[String]] =
	{
		val (name, lhg8, counts) = Spaces.find(_._1==plan.take(1)).get
		AtwMethodBuilder.SpliceSpace(name, plan.drop(1).toInt, lhg8, counts).splices(AtwMethodBuilder.comps.head)
	}

	def tables(plan: String): ColumnTables =
	{
		val f = new File("plan_"+plan+".bin")
		if (!f.exists) write(build(plan), f)
		read(f)
	}

	private def places(s: String): Array[Array[Int]] =
		net.snowtiger.ringing.PN.parse(s, 8).map{pn=> val r = net.snowtiger.ringing.Row(8).apply(pn); (1 to 8).map(b=> r.placeOf(b)).toArray}.toArray

	/** The line of every working bell over one lead, starting from the lead head. */
	def lines(pn: String): Seq[String] =
	{
		val h = places(pn); val full = h++h.take(15).reverse
		(2 to 8).map{ b=> var p = b; val sb = new StringBuilder; sb.append(p); for (c <- full) { p = c(p-1); sb.append(p) }; sb.toString }
	}

	/** Plan "newN" is line N of bestplans.txt, where every method has its own course set of seven coursing orders, in lead order. */
	def newPlan(line: Int): List[construct.MethodLeads] =
		scala.io.Source.fromFile("bestplans.txt").getLines().drop(line).next().split('|')(1).trim.split(' ').toList.zipWithIndex.map{p=>
			construct.MethodLeads(MethodCourse(8, p._2, 0, p._1.drop(2).split(',').toList.map(search.coursingorder.CoursingOrder(_))), p._1.take(1)) }

	def build(plan: String): ColumnTables =
	{
		val t = if (plan.startsWith("new")) ColumnTables.build(newPlan(plan.drop(3).toInt))
			else { val sp = splices(plan); val comp = AtwMethodBuilder.comps.head; ColumnTables.build(new InputComp(comp, comp.courses.zip(sp).map(p=> p._1.preferLength(p._2.size))), sp) }
		val ids = mutable.HashMap[String,Int]()
		var variants = 0
		val cols = t.columns.map(_.map{c=>
			variants+= c.pns.length
			new Column(c.pos, c.rows++lines(c.pns.head).map(l=> ids.getOrElseUpdate(l, 40320+ids.size)), c.methodMusic, c.total, c.r5678, c.queens, c.pns, c.start, c.above)})
		println("\nplan "+plan+" columns "+cols.map(_.length).sum+" place notation variants "+variants+" distinct lines "+ids.size)
		new ColumnTables(t.names, t.lhgs, cols)
	}

	def write(t: ColumnTables, f: File): Unit =
	{
		val o = new DataOutputStream(new BufferedOutputStream(new FileOutputStream(f), 1<<20))
		o.writeInt(t.names.length); t.names.foreach(o.writeUTF); t.lhgs.foreach(o.writeUTF)
		for (cs <- t.columns)
		{
			o.writeInt(cs.length)
			for (c <- cs) { o.writeInt(c.pos); c.rows.foreach(o.writeInt); o.writeInt(c.methodMusic); c.total.foreach(x=> o.writeShort(x)); c.r5678.foreach(x=> o.writeShort(x)); c.queens.foreach(o.writeBoolean); o.writeUTF(c.pns.mkString(",")); o.writeUTF(c.start); o.writeUTF(c.above) }
		}
		o.close()
	}

	def read(f: File): ColumnTables =
	{
		val i = new DataInputStream(new BufferedInputStream(new FileInputStream(f), 1<<20))
		val n = i.readInt; val names = Vector.fill(n)(i.readUTF); val lhgs = Vector.fill(n)(i.readUTF)
		val cols = Vector.fill(n){ val m = i.readInt; Array.fill(m)(new Column(i.readInt, Array.fill(231)(i.readInt), i.readInt, Array.fill(23)(i.readShort), Array.fill(23)(i.readShort), Array.fill(23)(i.readBoolean), i.readUTF.split(',').toList, i.readUTF.intern, i.readUTF.intern)) }
		i.close()
		val kept = cols.map(_.filter(c=> c.rows.distinct.length==c.rows.length).sortBy(_.pns.head))
		println("columns read "+cols.map(_.length).sum+", without a repeated blue line "+kept.map(_.length).sum)
		new ColumnTables(names, lhgs, kept)
	}
}

/** Anneals over whole compositions: frees many positions, then finds the best refill exactly. Unfilled positions carry a heavy penalty. */
class Engine(tables: ColumnTables, w: (Double,Double,Double), secs: Int, threads: Int, temp: Double, maxStart: Int, seed: Option[Array[Column]], rs: Int, quiet: Boolean = false, onFull: (Array[Column])=>Unit = _=> ())
{
	val hole0 = System.getProperty("hole","60").toDouble
	/** Rises steadily while the best composition still has gaps. */
	@volatile var HolePenalty = hole0
	val maxCands = System.getProperty("cands","5000").toInt
	val cap = System.getProperty("cap","700").toInt
	val holes = Array.tabulate(23)(p=> new Column(p, Array(), 0, new Array[Short](23), new Array[Short](23), new Array[Boolean](23), List("-"), "?"+p, "?"+p))
	val nIds = tables.columns.iterator.flatMap(_.iterator).map(_.rows.max).max+1
	def isHole(c: Column) = c.rows.length==0
	def nHoles(s: Array[Column]) = s.count(isHole)
	def value(s: Array[Column]) = Neighbourhood.score(s, w)._1-HolePenalty*nHoles(s)
	def varied(s: Array[Column]) =
		s.groupBy(_.start).values.forall(_.length<=maxStart) && s.map(c=> tables.lhgs(c.pos)+c.above).distinct.length==23

	val start = seed.getOrElse(holes.clone)
	val lock = new Object
	var best = start; var bestV = value(start)
	var firstFull = -1.0
	/** Best trade-offs seen between method music and composition music. */
	var pareto = List[(Score,Array[Column])]()
	val rounds = new AtomicLong; val full = new AtomicLong
	val t0 = System.currentTimeMillis(); val end = t0+secs*1000L
	def elapsed = (System.currentTimeMillis()-t0)/1000.0

	def record(s: Array[Column]): Unit = lock.synchronized {
		val v = value(s)
		if (nHoles(best)>0 && nHoles(s)==0) bestV = Double.NegativeInfinity
		if (nHoles(s)==0)
		{
			onFull(s)
			if (firstFull<0) { firstFull = elapsed; if (!quiet) println("%6.1fs first full composition %s".format(elapsed, Neighbourhood.score(s,w)._2)) }
			val z = Neighbourhood.score(s, w)._2
			def beats(a: Score, b: Score) = a.method>=b.method && a.total+a.r5678>=b.total+b.r5678
			if (!pareto.exists(p=> beats(p._1, z))) pareto = (z,s)::pareto.filterNot(p=> beats(z, p._1))
		}
		if (v>bestV+1e-9)
		{
			bestV = v; best = s
			if (!quiet) println("%6.1fs %.2f %s holes %d".format(elapsed, v, Neighbourhood.score(s,w)._2, nHoles(s)))
		}
	}

	val hpMin = System.getProperty("hmin","12").toDouble
	val fullsSeen = new AtomicLong

	/** Each thread raises its own gap penalty while it has gaps and lowers it while it has none, so it keeps passing through full compositions. */
	def work(t: Int): Unit =
	{
		val rnd = new Random(t*104729L+rs)
		var cur = start
		val occ = new Array[Boolean](nIds)
		var size = System.getProperty("size","15.5").toDouble
		var hp = System.getProperty("hp","80").toDouble
		var n0 = 0
		while (System.currentTimeMillis()<end)
		{
			n0+= 1
			val gaps = (0 until 23).filter(i=> isHole(cur(i)))
			hp = if (gaps.isEmpty) hp else math.min(1000, hp*1.03)
			def val0(s: Array[Column]) = Neighbourhood.score(s, w)._1-hp*nHoles(s)
			if (n0%600==0 && rnd.nextInt(3)==0) lock.synchronized { if (pareto.nonEmpty) cur = pareto.maxBy(p=> value(p._2))._2 }
			val curV = val0(cur)
			val holesNow = (0 until 23).filter(i=> isHole(cur(i)))
			val k = math.min(22, size.toInt+rnd.nextInt(3))
			val free = (rnd.shuffle(holesNow.toList).take(k)++rnd.shuffle((0 until 23).filterNot(holesNow.contains).toList)).take(k).toArray
			val r = if (rnd.nextInt(6)==0) rnd.nextInt(23) else Neighbourhood.score(cur,w)._2.rot
			def wt(c: Column) = if (isHole(c)) -hp else w._1*c.methodMusic+w._2*c.total(r)+w._3*c.r5678(r)
			val target = curV+temp*math.log(rnd.nextDouble()+1e-9)
			java.util.Arrays.fill(occ, false)
			var keep = 0.0
			for (i <- 0 until 23; if !free.contains(i)) { keep+= wt(cur(i)); for (x <- cur(i).rows) occ(x) = true }
			var c = free.map(i=> tables.columns(i).filter(x=> { var ok = true; var j = 0; val rs = x.rows; while (ok && j<231) { if (occ(rs(j))) ok = false; j+= 1 }; ok }):+holes(i))
			val mx = c.map(_.map(wt).max); val tot = mx.sum+keep
			c = c.zip(mx).map(p=> p._1.filter(x=> tot-p._2+wt(x)>target))
			var n = c.map(_.length).sum
			if (n>maxCands)
			{
				if (holesNow.isEmpty) size-= 0.1
				val keepP = maxCands.toDouble/n
				c = c.map(cs=> cs.filter(x=> isHole(x) || rnd.nextDouble()<keepP))
				n = c.map(_.length).sum
			}
			if (c.forall(_.length>0))
			{
				val q = new Bounded(c, wt, nIds)
				var bs: Array[Column] = null; var bv = 0.0
				q.maximise(target-keep, math.min(end, System.currentTimeMillis()+cap))
				{ (part,sum)=>
					val sol = cur.clone; for (x <- part) sol(x.pos) = x
					if ((0 until 23).exists(i=> sol(i) ne cur(i)) && varied(sol)) { bs = sol; bv = sum; if (nHoles(sol)==0) { full.incrementAndGet(); record(sol) }; sum }
					else if (bs==null) target-keep else bv
				}
				if (q.truncated) size-= 0.3 else if (n<maxCands/2) size+= 0.1
				if (bs!=null) cur = bs
			}
			size = math.max(6, math.min(20, size))
			rounds.incrementAndGet()
		}
	}

	def text(s: Array[Column]) = "SOLUTION: "+Neighbourhood.score(s,w)._2+": "+s.map(c=> "C"+tables.names(c.pos)+"/"+c.pns.mkString(",")+" ("+c.methodMusic+")").mkString(" ")

	def run(): Unit =
	{
		val ts = (0 until threads).map(t=> new Thread(()=> work(t)))
		ts.foreach(_.start()); ts.foreach(_.join())
		if (quiet) return
		println("rounds "+rounds+" full compositions "+full+" first after "+firstFull+"s")
		println("starts "+best.map(_.start).groupBy(identity).view.mapValues(_.length).toList.sortBy(-_._2).mkString(" "))
		println("RESULT "+text(best))
		for (p <- pareto.sortBy(-_._1.method)) println("PARETO "+text(p._2))
	}
}

object Engine
{
	def main(args: Array[String]): Unit =
	{
		def prop(k: String, d: String) = System.getProperty(k, d)
		val t = Plans.tables(prop("plan","l1"))
		val seed = if (prop("seed","none")=="none") None else Some(TableCache.find(t, scala.io.Source.fromFile(prop("seed","")).mkString))
		for (ws <- prop("w","0.1,1,1").split(';'))
		{
			val w = ws.split(',').map(_.toDouble) match { case Array(a,b,c) => (a,b,c) }
			println("=== plan "+prop("plan","l1")+" weights "+w+" columns "+t.names.indices.map(i=> t.names(i)+t.lhgs(i)+":"+t.columns(i).length).mkString(" "))
			new Engine(t, w, prop("secs","60").toInt, prop("threads","4").toInt, prop("temp","4").toDouble, prop("maxStart","6").toInt, seed, prop("rs","1").toInt).run()
		}
	}
}
