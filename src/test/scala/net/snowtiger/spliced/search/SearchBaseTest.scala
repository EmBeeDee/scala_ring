package net.snowtiger.spliced.search

import java.io.{OutputStream, PrintStream}

import net.snowtiger.ringing.{NamedMethod, Row}
import net.snowtiger.spliced.composition.Composition
import net.snowtiger.spliced.tables.Node
import org.junit.Assert._
import org.junit.Test

import scala.collection.immutable.TreeSet

/** Uses a real three-course plan (three homes) with two methods, which is small enough to build quickly. */
class SearchBaseTest
{
	import SearchBaseTest._

	private val search = new SearchBase(ThreeHomes)
	{
		def varyCompsUntilScoreMaximized(sortedSeeds: TreeSet[Composition]): Unit = {}
	}
	private val seed = search.buildTables().head
	search.bestComps = TreeSet(seed)
	search.highestMusicComp = seed

	private def alternatives(pos: Int) = search.tables.nodeAlternatives(seed.nodes(pos).startLH).toList

	/** Distinct compositions, best first, each differing from the seed only in the first node. */
	private val distinctComps: List[Composition] =
		(TreeSet[Composition]() ++ alternatives(0).map((n)=> Composition(n::seed.nodes.tail, search.tables))).toList

	private def methodStrings(comps: Iterable[Composition]) = comps.map(_.callingString).toSet

	@Test def seedIsTrueSingleMethodTouch(): Unit =
	{
		assertEquals(3, seed.nodes.size)
		assertEquals(672, seed.length)
		assertTrue(seed.isTrue)
		assertEquals(Set(ThreeHomes.cambridge), seed.methodsUsed)
	}

	@Test def keepCompAddsUntilFull(): Unit =
	{
		val kept = distinctComps.take(3).foldLeft(TreeSet[Composition]()){ (set, c)=> search.keepComp(c, set, 10) }
		assertEquals(methodStrings(distinctComps.take(3)), methodStrings(kept))
	}

	@Test def keepCompReplacesWorstWhenFull(): Unit =
	{
		val best = distinctComps.head
		val worst = distinctComps.last
		assertTrue(best.score > worst.score)
		assertEquals(methodStrings(List(best)), methodStrings(search.keepComp(best, TreeSet(worst), 1)))
		assertEquals(methodStrings(List(best)), methodStrings(search.keepComp(worst, TreeSet(best), 1)))
	}

	@Test def keepCompsKeepsEveryCompWhenThereIsRoom(): Unit =
	{
		val comps = distinctComps.take(3)
		assertEquals(3, methodStrings(comps).size)
		assertEquals(methodStrings(comps), methodStrings(search.keepComps(comps, TreeSet(), 10)))
	}

	@Test def geneticSearchKeepsAllChildrenOfAPair(): Unit =
	{
		val genetic = new GeneticSearch(ThreeHomes)
		val start = genetic.buildTables().head
		genetic.bestComps = TreeSet(start)
		genetic.highestMusicComp = start
		val other = findTrueCompDifferingInTwoNodes(genetic, start)
		val children = genetic.mate(start, other)
		assertTrue("Need several children for this test, got "+children.size, children.size > 1)
		val (_, kept) = genetic.findMates(TreeSet(start, other), 20, 20)
		assertEquals(methodStrings(children), methodStrings(kept))
	}

	private def findTrueCompDifferingInTwoNodes(searcher: SearchBase, comp: Composition): Composition =
	{
		def alts(pos: Int) = searcher.tables.nodeAlternatives(comp.nodes(pos).startLH).iterator.filter(_.n!=comp.nodes(pos).n)
		val last = comp.nodes(2)
		val candidates = for (a <- alts(0); if a.trueWith(comp.nodes.tail); b <- alts(1); if b.trueWith(List(a, last)))
			yield Composition(List(a, b, last), searcher.tables)
		candidates.next()
	}

	@Test def findTrueNodeSequencesGivesOnlyMutuallyTrueNodes(): Unit =
	{
		val alts = List(alternatives(0).take(10).toArray, alternatives(1).take(10).toArray)
		val found = search.findTrueNodeSequences(alts.head.toList.map(List(_)), alts.tail).toSet
		val expected = (for (a <- alts(0); b <- alts(1); if b.trueWith(List(a))) yield List(b, a)).toSet
		assertFalse(expected.isEmpty)
		assertEquals(expected, found)
	}

	@Test def partitionByTruthSeparatesFalseNodes(): Unit =
	{
		val node = seed.nodes.head
		val others = alternatives(1)
		val (trueNodes, falseNodes) = search.partitionByTruth(node, others)
		assertEquals(others.size, trueNodes.size+falseNodes.size)
		assertTrue(trueNodes.forall((n)=> rowsOf(node).intersect(rowsOf(n)).isEmpty))
		assertTrue(falseNodes.forall((n)=> rowsOf(node).intersect(rowsOf(n)).nonEmpty))
	}

	private def rowsOf(node: Node): Set[Row] = node.toLeads.flatMap(_.getRows).toSet

	@Test def reassembleCompRestoresNodeOrder(): Unit =
	{
		val replacement = alternatives(1).find(_.n!=seed.nodes(1).n).get
		val comp = search.reassembleComp(Nil, seed, 0, List(seed.nodes(0), seed.nodes(2)), List(replacement))
		assertEquals(List(seed.nodes(0), replacement, seed.nodes(2)), comp.nodes)
	}

	@Test def makeTrueGivesTrueCompsContainingTheNewNode(): Unit =
		for (node <- alternatives(0).take(30); comps <- search.makeTrue(seed, Nil, node, seed.nodes.tail, 2); comp <- comps)
		{
			assertTrue(comp.isTrue)
			assertEquals(node, comp.nodes.head)
		}

	@Test def randomMoveAllowFalseChangesAtMostOneNode(): Unit =
		for (_ <- 1 to 100; moved <- search.randomMoveAllowFalse(seed, 0))
			assertEquals(1, moved.nodes.zip(seed.nodes).count((p)=> p._1!=p._2))
}

object SearchBaseTest
{
	object ThreeHomes extends SearchDefinitionBase
	{
		override val logger = new PrintStream(OutputStream.nullOutputStream())
		val cambridge = NamedMethod("Cambridge", 8, "-38-14-1258-36-14-58-16-78", "12")
		val yorkshire = NamedMethod("Yorkshire", 8, "-38-14-58-16-12-38-14-78", "12")
		val methods = List(yorkshire, cambridge)
		val calling = "HHH"
		def scoreFn(comp: Composition) = 1000*comp.methodsUsed.size + 10*comp.com + comp.music(0)
	}
}
