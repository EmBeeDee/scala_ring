package net.snowtiger.spliced.search

import net.snowtiger.spliced.composition.Composition

import scala.collection.immutable.TreeSet


/**
 * @author mark
 */

trait SearchFactory
{
	var search:SearchBase = null

	def greedy(searchDef: SearchDefinition) =
		 doSearch(new GreedySearch(searchDef))

	def onenudge(searchDef: SearchDefinition) =
		doSearch(new OneNudgeSearch(searchDef))

	def squeeze(searchDef: SearchDefinition) =
		doSearch(new SqueezeSearch(searchDef))

	def anneal(searchDef: SearchDefinition) =
		doSearch(new SimulatedAnnealingSearch(searchDef))

	def reanneal(searchDef: SearchDefinition) =
		doSearch(new RepeatedAnnealingSearch(searchDef))

	def tunnel(searchDef: SearchDefinition) =
		doSearch(new StochasticTunnellingSearch(searchDef))

	def genetic(searchDef: SearchDefinition) =
		doSearch(new GeneticSearch(searchDef))

	private def doSearch(searcher: SearchBase): TreeSet[Composition] = {
		search = searcher
		searcher.varyFromSeed()
	}
}