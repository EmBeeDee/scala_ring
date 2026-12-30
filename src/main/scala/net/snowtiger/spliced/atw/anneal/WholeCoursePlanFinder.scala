package net.snowtiger.spliced.atw.anneal

import java.io.{OutputStream, PrintStream}

import net.snowtiger.ringing.PN
import net.snowtiger.spliced.atw.NewAtwGroupFinder
import net.snowtiger.spliced.composition.Stage
import net.snowtiger.spliced.search.coursingorder.CoursingOrder

import scala.util.Random

/**
 * Finds plans for 23 methods on 23 whole courses, where each method rings its seven leads in different places in the courses
 * found by NewAtwGroupFinder. Each plan is made of three blocks of methods which between them fill all the leads of their courses:
 * nine methods on nine courses and seven on seven, all with positive coursing orders, and another seven on seven negative ones.
 * <p>
 * Bobs join courses in threes, so can only ever join up an odd number of blocks of the same sign; the singles between the
 * positive and negative courses are what make it possible to join everything into one round block.
 *
 * @author mark
 */
class WholeCoursePlanFinder(random: Random)
{
	import WholeCoursePlanFinder._

	/** Keeps going until it finds a plan, which usually takes less than a second once the first has been found. */
	def findPlan(): AtwPlan = Iterator.continually(growNineBlock()).flatten.flatMap(plansUsing).next()

	/** All the methods which could go in the nine block, as the course rung at each lead by each method. */
	private lazy val placements: Array[Array[Int]] =
		CourseSets.filter(_.groupBy(identity).values.forall(_.size<=MaxLeadsInCourse)).flatMap(relabel(_, positive = true)).distinct.map(_.toArray).toArray

	/**
	 * Chooses methods one at a time to fill the leads of nine courses exactly, always filling the lead with fewest methods available.
	 * Returns None if it gets stuck, which happens around nine times out of ten.
	 */
	private[anneal] def growNineBlock(): Option[Block] =
	{
		var nodes = 0
		def grow(chosen: List[Array[Int]], used: Array[Long], courses: Long, available: Array[Array[Int]]): Option[List[Array[Int]]] =
		{
			nodes+= 1
			if (nodes>MaxNodes)
				None
			else if (chosen.size==NineBlock)
				Some(chosen)
			else
			{
				val fitting = available.filter(m=> Leads.forall(lead=> (used(lead)>>m(lead)&1)==0) && java.lang.Long.bitCount(courses|courseMask(m))<=NineBlock)
				val counts = Array.ofDim[Int](CoursesOfEachSign, nLeads)
				for (m <- fitting; lead <- Leads)
					counts(m(lead))(lead)+= 1
				val toFill = for (course <- 0 until CoursesOfEachSign; if (courses>>course&1)==1; lead <- Leads; if (used(lead)>>course&1)==0) yield (course, lead)
				if (toFill.isEmpty)
					None
				else
				{
					val (course, lead) = toFill.minBy(p=> counts(p._1)(p._2))
					def newCourses(m: Array[Int]) = java.lang.Long.bitCount(courseMask(m) & ~courses)
					val toTry = fitting.filter(_(lead)==course).map(m=> (newCourses(m)*4+random.nextInt(6), m)).sortBy(_._1).map(_._2)
					toTry.iterator.map(add(_, chosen, used, courses, fitting)).collectFirst{ case Some(block) => block }
				}
			}
		}
		def add(m: Array[Int], chosen: List[Array[Int]], used: Array[Long], courses: Long, available: Array[Array[Int]]) =
			grow(m::chosen, Leads.map(lead=> used(lead)|1L<<m(lead)).toArray, courses|courseMask(m), available)

		add(placements(random.nextInt(placements.length)), Nil, new Array[Long](nLeads), 0L, placements).map(ms=> Block(ms.map(_.toVector).toVector))
	}

	/** Tries every pair of seven blocks with the given nine block, and yields a plan for each set of courses which can be made to work. */
	private[anneal] def plansUsing(nine: Block): Iterator[AtwPlan] =
		for (positive <- PositiveSevens.iterator; if (positive.mask&nine.mask)==0;
				 courses = positive.mask|nine.mask;
				 bobs = countBobs(courses);
				 negative <- NegativeSevens.iterator; if canJoin(courses, bobs, negative);
				 plan <- Iterator.fill(Attempts)(makePlan(nine, positive, negative)).flatten.take(1))
			yield plan

	/** Checks that there are enough places to call to join all the courses, and that none is out of reach. */
	private def canJoin(positive: Long, positiveBobs: Int, negative: Block): Boolean =
	{
		var joins = 2*(positiveBobs+negative.bobs)
		for (course <- negative.courses)
			joins+= java.lang.Long.bitCount(SinglePartners(course-CoursesOfEachSign)&positive)
		joins>=nMethods-1 && allLinked(coursesIn(positive).toSet++negative.courses)
	}

	private def allLinked(courses: Set[Int]): Boolean =
	{
		val links = Links.filter(_.courses.forall(courses.contains))
		def reach(from: Set[Int]): Set[Int] =
		{
			val to = from++links.filter(_.courses.exists(from.contains)).flatMap(_.courses)
			if (to==from) from else reach(to)
		}
		reach(Set(courses.head))==courses
	}

	private def makePlan(nine: Block, positive: Block, negative: Block): Option[AtwPlan] =
		for (leadOrders <- chooseLeadOrders(nine);
				 plan <- join(nine.methods++positive.methods++negative.methods, leadOrders);
				 if plan.isComplete && canStart(plan))
			yield plan

	/**
	 * Chooses how many leads each method moves the course on by, from 1 (group a) to 6 (group f), first for the nine block then the
	 * seven blocks. No two leads in a course may lead to the same place, and every seven block course must come round as a whole.
	 */
	private def chooseLeadOrders(nine: Block): Option[Vector[Int]] =
	{
		def tooMany(orders: Seq[Int]) = orders.groupBy(identity).values.exists(_.size>MaxInGroup)

		var nodes = 0
		def choose(chosen: Map[Int,Int], reached: Set[(Int,Int)]): Option[Map[Int,Int]] =
		{
			nodes+= 1
			if (chosen.size==NineBlock)
				Some(chosen)
			else if (nodes>MaxNodes)
				None
			else
			{
				def reaches(method: Int, order: Int) = Leads.map(lead=> (nine.methods(method)(lead), (lead+order)%nLeads))
				val choices = nine.methods.indices.filterNot(chosen.contains).map(m=> (m, LeadOrders.filter(o=>
					!tooMany(o::chosen.values.toList) && !reaches(m, o).exists(reached.contains))))
				val (method, orders) = random.shuffle(choices).minBy(_._2.size)
				random.shuffle(orders).iterator.map(o=> choose(chosen+(method->o), reached++reaches(method, o))).collectFirst{ case Some(all) => all }
			}
		}

		// The methods of a seven block follow each other round the course in the same way in every course, so any cycle of them will do
		def sevenOrders() =
		{
			val cycle = random.shuffle(Leads.toVector)
			val moves = cycle.zip(cycle.tail:+cycle.head).map(p=> p._1 -> math.floorMod(p._2-p._1, nLeads)).toMap
			Leads.map(m=> moves(math.floorMod(-m, nLeads))).toVector
		}

		choose(Map(), Set()).flatMap{(orders)=>
			val nineOrders = nine.methods.indices.map(orders).toVector
			Iterator.fill(MaxCycles)(nineOrders++sevenOrders()++sevenOrders()).find(!tooMany(_))
		}
	}

	/** Adds and removes calls at random to join the plain courses into one round block, then takes out any which are not needed. */
	private def join(methods: Vector[Vector[Int]], leadOrders: Vector[Int]): Option[AtwPlan] =
	{
		def slot(course: Int, lead: Int) = course*nLeads+lead
		val methodAt = Array.fill(AllCourses*nLeads)(-1)
		val plainNext = new Array[Int](AllCourses*nLeads)
		for ((courses, m) <- methods.zipWithIndex; lead <- Leads)
		{
			methodAt(slot(courses(lead), lead)) = m
			plainNext(slot(courses(lead), lead)) = slot(courses(lead), (lead+leadOrders(m))%nLeads)
		}
		// The lead rung in place of each lead because of a call just before it
		val instead = Array.tabulate(methodAt.length)(identity)
		val callBefore = Array.fill(methodAt.length)(AtwPlan.Plain)
		val rung = methodAt.indices.filter(methodAt(_)>=0)
		val links = Links.filter(_.courses.forall(c=> methodAt(slot(c, 0))>=0))

		def next(s: Int) = instead(plainNext(s))

		def countBlocks(): Int =
		{
			val seen = new Array[Boolean](methodAt.length)
			rung.count{(start)=>
				val isNew = !seen(start)
				var s = start
				while (!seen(s))
				{
					seen(s) = true
					s = next(s)
				}
				isNew
			}
		}

		/** Returns false, having done nothing, if there is another call in the way. */
		def switch(link: CourseLink): Boolean =
		{
			val slots = link.courses.map(slot(_, link.lead))
			if (slots.forall(callBefore(_)==link.call) && instead(slots.head)==slots(1))
			{
				for (s <- slots)
				{
					instead(s) = s
					callBefore(s) = AtwPlan.Plain
				}
				true
			}
			else if (slots.forall(callBefore(_)==AtwPlan.Plain))
			{
				for ((s, to) <- slots.zip(slots.tail:+slots.head))
				{
					instead(s) = to
					callBefore(s) = link.call
				}
				true
			}
			else
				false
		}

		var blocks = countBlocks()
		var step = 0
		while (blocks>1 && step<MaxJoinSteps)
		{
			val link = links(random.nextInt(links.size))
			if (switch(link))
			{
				val newBlocks = countBlocks()
				if (newBlocks<=blocks || random.nextInt(25)==0)
					blocks = newBlocks
				else
					switch(link)
			}
			step+= 1
		}

		if (blocks>1)
			None
		else
		{
			for (link <- links; if link.courses.forall(c=> callBefore(slot(c, link.lead))==link.call))
				if (switch(link) && countBlocks()>1)
					switch(link)
			val start = rung.find(_%nLeads==0).get
			val slots = start::Iterator.iterate(next(start))(next).takeWhile(_!=start).toList
			def letter(m: Int) = ('A'+m).toChar
			Some(AtwPlan(methods.indices.map(m=> letter(m) -> LHGroups(leadOrders(m)-1)).toMap,
				slots.map(s=> PlanLead(letter(methodAt(s)), callBefore(plainNext(s)))).toVector))
		}
	}
}

object WholeCoursePlanFinder
{
	val nMethods = 23
	val nLeads = 7
	private val NineBlock = 9
	private val Leads = 0 until nLeads
	private val LeadOrders = (1 to 6).toList
	private val LHGroups = Vector("a","b","c","d","e","f")

	/** A method in the nine block may ring up to this many of its leads in the same course. */
	private val MaxLeadsInCourse = 2
	private val MaxInGroup = 6
	private val MaxNodes = 1500
	private val MaxCycles = 40
	private val MaxJoinSteps = 1500
	private val Attempts = 12

	private val Courses = CoursingOrder.positive++CoursingOrder.negative
	private val CourseNumbers = Courses.zipWithIndex.toMap
	private val AllCourses = Courses.size
	private val CoursesOfEachSign = AllCourses/2

	/** A call made at the same point in two or three courses, with each course leading to the next in the list, and the last to the first. */
	private case class CourseLink(call: Char, lead: Int, courses: Vector[Int])

	private val Links: Vector[CourseLink] =
	{
		def called(course: Int, lead: Int, call: PN): Option[Int] =
		{
			val leadHead = Courses(course).toCourseHead(AtwPlan.nbells).apply(Stage(AtwPlan.nbells).LeadheadsByNumber(lead).toPerm)
			AtwPlan.courseLead(leadHead.apply(PN("12")).apply(call)).filter(_._2==lead).map(p=> CourseNumbers(p._1))
		}
		def cycle(course: Int, lead: Int, call: PN, size: Int): Option[Vector[Int]] =
		{
			val courses = Iterator.iterate(Option(course))(_.flatMap(called(_, lead, call))).take(size+1).toVector
			if (courses.forall(_.isDefined) && courses.last==courses.head && courses.flatten.min==course) Some(courses.init.flatten) else None
		}
		for (course <- Courses.indices.toVector; lead <- Leads; (call, pn, size) <- List((AtwPlan.Bob, AtwPlan.BobPN, 3), (AtwPlan.Single, AtwPlan.SinglePN, 2));
				 courses <- cycle(course, lead, pn, size))
			yield CourseLink(call, lead, courses)
	}

	private val PositiveBobs: Array[Long] = Links.filter(l=> l.call==AtwPlan.Bob && l.courses.head<CoursesOfEachSign).map(l=> courseMask(l.courses.toArray)).toArray
	private val NegativeBobs = Links.filter(l=> l.call==AtwPlan.Bob && l.courses.head>=CoursesOfEachSign).map(l=> courseMask(l.courses.toArray)).toArray

	/** The positive courses which can be reached from each negative course by a single. */
	private val SinglePartners: Array[Long] =
	{
		val partners = new Array[Long](CoursesOfEachSign)
		for (link <- Links; if link.call==AtwPlan.Single)
			partners(link.courses.max-CoursesOfEachSign)|= 1L<<link.courses.min
		partners
	}

	/** One bit for each course; the courses must all be of the same sign. */
	private def courseMask(courses: Array[Int]) =
	{
		var mask = 0L
		var i = 0
		while (i<courses.length)
		{
			mask|= 1L<<(courses(i)%CoursesOfEachSign)
			i+= 1
		}
		mask
	}

	private def coursesIn(mask: Long) = (0 until CoursesOfEachSign).filter(c=> (mask>>c&1)==1)

	private def countBobs(positive: Long) = PositiveBobs.count(bob=> (bob&positive)==bob)

	/** Methods which between them ring every lead of their courses once, given as the course rung at each lead by each method. */
	private[anneal] case class Block(methods: Vector[Vector[Int]])
	{
		val courses = methods.flatten.distinct
		val mask = courseMask(courses.toArray)
		val bobs = (if (courses.head<CoursesOfEachSign) PositiveBobs else NegativeBobs).count(bob=> (bob&mask)==bob)
	}

	/** Every way for one method to ring all the work with its leads in whole courses, up to swapping the bells round. */
	private lazy val CourseSets: List[List[CoursingOrder]] =
		Console.withOut(new PrintStream(new OutputStream { def write(b: Int): Unit = {} })){ NewAtwGroupFinder.findCourseSets() }.map(_.cos)

	private def relabel(cos: List[CoursingOrder], positive: Boolean): Seq[Vector[Int]] =
		(if (positive) CoursingOrder.positive else CoursingOrder.negative).map(by=> cos.map(co=> CourseNumbers(co.permBellsBy(by))).toVector)

	/** A method which rings its seven leads in different courses makes a complete block with the six others which start later in its list. */
	private def sevenBlocks(positive: Boolean): Vector[Block] =
		CourseSets.filter(_.distinct.size==nLeads).flatMap(relabel(_, positive)).distinctBy(_.toSet).
				map(courses=> Block(Leads.map(i=> courses.drop(i)++courses.take(i)).toVector)).toVector
	private lazy val PositiveSevens = sevenBlocks(positive = true)
	private lazy val NegativeSevens = sevenBlocks(positive = false)

	/** The first three changes a method can have. */
	private val Starts: Vector[Vector[PN]] =
	{
		val cross = PN("x")
		val places = Vector("38","36","34","58","56").map(PN(_))
		places.map(Vector(cross, _, cross))++(for (first <- places; third <- places) yield Vector(first, cross, third))
	}

	/** Checks whether there is a choice of the first three changes for every method which leaves them all true with each other. */
	def canStart(plan: AtwPlan): Boolean =
	{
		val nMethods = plan.letters.size
		val rows = plan.methodLeads.map(m=> Starts.map{(start)=>
			val rung = m.rows.flatMap(r=> start.scanLeft(MajorRows.numberOf(r))((row, pn)=> MajorRows.after(pn)(row)))
			if (rung.distinct.size==rung.size) rung.toSet else Set[Int]()
		}).toVector

		/** For each method and start, one bit for each start of each other method which is true with it. */
		val trueWith = Array.fill(nMethods, Starts.size)(Array.fill(nMethods)((1<<Starts.size)-1))
		val users = (for (m <- rows.indices; s <- Starts.indices; row <- rows(m)(s)) yield row -> (m, s)).groupMap(_._1)(_._2)
		for (sharing <- users.values; (m, s) <- sharing; (m2, s2) <- sharing; if m!=m2)
			trueWith(m)(s)(m2)&= ~(1<<s2)

		/** Removes starts until every one left is true with at least one start of every other method; None if a method has none left. */
		def prune(left: Vector[Int]): Option[Vector[Int]] =
		{
			val pruned = left.zipWithIndex.map{ case (starts, m) =>
				Starts.indices.filter(s=> (starts>>s&1)==1 && left.indices.forall(m2=> m2==m || (trueWith(m)(s)(m2)&left(m2))!=0)).map(1<<_).sum }
			if (pruned.contains(0)) None else if (pruned==left) Some(left) else prune(pruned)
		}

		var nodes = 0
		def choose(left: Vector[Int]): Boolean =
		{
			nodes+= 1
			val open = left.indices.filter(m=> Integer.bitCount(left(m))>1)
			open.isEmpty || nodes<=MaxStartNodes && {
				val m = open.minBy(m=> Integer.bitCount(left(m)))
				Starts.indices.filter(s=> (left(m)>>s&1)==1).exists(s=> prune(left.updated(m, 1<<s)).exists(choose))
			}
		}
		prune(rows.map(_.zipWithIndex.collect{ case (r, s) if r.nonEmpty => 1<<s }.sum)).exists(choose)
	}
	private val MaxStartNodes = 400

	def main(args: Array[String]): Unit =
	{
		val finder = new WholeCoursePlanFinder(new Random())
		while (true)
		{
			val plan = finder.findPlan()
			println(plan.description)
			println(plan)
		}
	}
}
